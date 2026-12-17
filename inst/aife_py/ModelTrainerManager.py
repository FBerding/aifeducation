# This file is part of the R package "aifeducation".
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License version 3 as published by
# the Free Software Foundation.
#
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>


import gc
import os
import uuid
from pathlib import Path
from typing import Any

import numpy as np
import torch

from .aife_device import resolve_ddp_backend, resolve_device_dtype
from .aife_types import ddp_backend_name
from .CLSConfigs import (
    BaseTrainConfig,
    PrototypeClassifierTrainConfig,
    StandardClassifierTrainConfig,
    TEFeatureExtractorTrainConfig,
)
from .CLSDatasets import (
    InMemoryDataset,
    add_column_to_dataset,
    convert_to_fixed_shape_float32,
    resolve_load_in_memory,
)
from .CLSModelTrainers import (
    ModelTrainerBase,
    PrototypeClassifierTrainer,
    StandardClassifierTrainer,
    TEFeatureExtractorTrainer,
)
from .logging_utils import get_logger
from .runtime.context import RuntimeContext
from .runtime.runners import run_training_ddp, run_training_single

TRAINER_CLS: dict[str, type[ModelTrainerBase]] = {
    "ClassifierStandard": StandardClassifierTrainer,
    "ClassifierPrototype": PrototypeClassifierTrainer,
    "TEFeatureExtractor": TEFeatureExtractorTrainer,
}
TRAINER_CONFIG_CLS: dict[str, type[BaseTrainConfig]] = {
    "ClassifierStandard": StandardClassifierTrainConfig,
    "ClassifierPrototype": PrototypeClassifierTrainConfig,
    "TEFeatureExtractor": TEFeatureExtractorTrainConfig,
}


logger = get_logger("aife_py.trainer_manager")


class ModelTrainerManager:
    tokenized_dataset_dir: str
    model_args: dict[str, Any]
    reduced_train_args: dict[str, Any]
    # Data sets passed directly to the trainer. None if the trainer loads them from disk.
    in_memory_datasets: dict[str, InMemoryDataset] | None

    def __init__(
        self,
        model_type: str,
        ddp_use: bool,
        train_args: dict[str, Any],
        tmp_dir: str,
    ):
        self.model_type = model_type
        self.ddp_use = ddp_use
        self.train_args = train_args
        self.reduced_train_args = self.train_args.copy()
        self.tmp_dir = tmp_dir
        self.in_memory_datasets = None

        self.metric_storage_path = Path(self.tmp_dir) / "metric_storage.npz"

        self.device, self.dtype = resolve_device_dtype()
        self.backend: ddp_backend_name = resolve_ddp_backend(device=self.device)

        self.trainer_cls: type[ModelTrainerBase] = TRAINER_CLS[self.model_type]
        self.trainer_config_cls: type[BaseTrainConfig] = TRAINER_CONFIG_CLS[
            self.model_type
        ]

    def init_trainer(self):
        self.prepare_data()

        # Add cnfig Information
        return self.trainer_cls(
            runtime_context=RuntimeContext(),
            config=self.trainer_config_cls(**self.reduced_train_args),
            tokenized_dataset_dir=self.tokenized_dataset_dir,
            model_args=self.model_args,
            metric_storage_path=self.metric_storage_path,
            in_memory_datasets=self.in_memory_datasets,
        )

    def calc_lr_rate(self, epochs: int):
        # Init Trainer
        trainer = self.init_trainer()
        # Start Estimation
        estimates = trainer.calc_lr_rate(epochs)
        return estimates

    def prepare_data(self):
        # --- Model Args ---
        self.model_args = {
            "model_class_name": self.train_args["model"].__class__.__name__,
            "model_config": self.train_args["model"].config,
            "model_weights_path": f"{self.tmp_dir}/nn_weights.pt",
        }

        torch.save(
            self.train_args["model"].state_dict(), self.model_args["model_weights_path"]
        )

        self.reduced_train_args.pop("model")
        # ----------------

        # --- Datasets ---
        self.tokenized_dataset_dir = f"{self.tmp_dir}/tokenized_datasets"

        split_datasets = {}
        for split_name in ("train", "val", "test"):
            arg_name = f"{split_name}_data"
            if arg_name in self.train_args:
                self.reduced_train_args.pop(arg_name, None)

                if self.train_args[arg_name] is not None:
                    split_datasets[split_name] = self.train_args[arg_name]

        # Sample weights for the cases of the training data. They are added to
        # the training data here and are not part of the trainer config.
        sample_weights = self.reduced_train_args.pop("sample_weights", None)
        if sample_weights is not None:
            sample_weights = np.asarray(sample_weights, dtype=np.float32).reshape(-1)

        # Decide once for all processes whether the trainer loads the data
        # sets into memory. The trainer gets "always" or "never".
        in_memory, message = resolve_load_in_memory(
            mode=self.train_args.get("load_in_memory") or "auto",
            datasets=list(split_datasets.values()),
            ddp_use=self.ddp_use,
        )
        logger.info(message)
        self.reduced_train_args["load_in_memory"] = "always" if in_memory else "never"

        if in_memory:
            # Only possible without DDP. The trainer runs in this process and gets
            # the data sets directly. Writing them to disk and reading them again
            # is not necessary.
            self.in_memory_datasets = {
                split_name: InMemoryDataset(dataset)
                for split_name, dataset in split_datasets.items()
            }
            if sample_weights is not None:
                self.in_memory_datasets["train"].add_column(
                    "sample_weights", torch.from_numpy(sample_weights)
                )
        else:
            self.in_memory_datasets = None
            for split_name, dataset in split_datasets.items():
                dataset_path = f"{self.tokenized_dataset_dir}/{split_name}_dataset"
                # Data sets read from disk in every epoch are read faster as
                # Array2D with float32.
                self.save_fixed_shape_float32(
                    dataset,
                    dataset_path,
                    sample_weights=sample_weights if split_name == "train" else None,
                )
        # ----------------

        # --- Class Weights ---
        if "class_weights" in self.reduced_train_args:
            self.reduced_train_args["class_weights"] = (
                self.reduced_train_args["class_weights"].numpy().tolist()
            )
        # ----------------

    def save_fixed_shape_float32(
        self, dataset, dataset_path: str, sample_weights: np.ndarray | None = None
    ) -> None:
        conversion_dir = Path(self.tmp_dir) / "dataset_conversion"
        conversion_dir.mkdir(parents=True, exist_ok=True)
        cache_file = conversion_dir / f"{uuid.uuid4().hex}.arrow"

        converted = convert_to_fixed_shape_float32(
            dataset=dataset,
            cache_file_name=str(cache_file),
        )
        # A data set that is already stored as Array2D with float32 is not
        # converted and can still have an indices mapping. add_column would
        # then copy the whole data set into memory. The mapping is written to
        # the cache file instead.
        if sample_weights is not None and converted._indices is not None:
            converted = converted.flatten_indices(cache_file_name=str(cache_file))
        # The data set has no indices mapping. Adding the weights does not copy
        # the other columns.
        if sample_weights is not None:
            converted = add_column_to_dataset(converted, "sample_weights", sample_weights)
        converted.save_to_disk(dataset_path)

        # The cache file is only needed for writing the data set
        del converted
        gc.collect()
        try:
            if cache_file.exists():
                os.remove(cache_file)
        except OSError:
            pass

    def do_training(self):
        self.prepare_data()

        # If no ddp should be used
        if self.ddp_use == False:
            run_training_single(
                device=self.device,
                dtype=self.dtype,
                trainer_cls=self.trainer_cls,  # pyright: ignore[reportArgumentType]
                # trainer parameters for init method below:
                config=self.trainer_config_cls(**self.reduced_train_args),
                tokenized_dataset_dir=self.tokenized_dataset_dir,
                model_args=self.model_args,
                metric_storage_path=self.metric_storage_path,
                in_memory_datasets=self.in_memory_datasets,
            )
        # If ddp should be used
        else:
            run_training_ddp(
                backend=self.backend,
                device=self.device,
                dtype=self.dtype,
                trainer_cls=self.trainer_cls,  # pyright: ignore[reportArgumentType]
                # trainer parameters for init method below:
                config=self.trainer_config_cls(**self.reduced_train_args),
                tokenized_dataset_dir=self.tokenized_dataset_dir,
                model_args=self.model_args,
                metric_storage_path=self.metric_storage_path,
            )

        return ModelTrainerBase.load_metric_storage(self.metric_storage_path)
