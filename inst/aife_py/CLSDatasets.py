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

from typing import Any

import numpy as np
import pyarrow as pa
import torch
from datasets import Array2D, Dataset, Features

from .logging_utils import get_logger

logger = get_logger("aife_py.datasets")

LOAD_IN_MEMORY_MODES = ("auto", "always", "never")

# Share of the available memory a data set may use in mode "auto".
AUTO_MEMORY_SHARE = 0.5


def _formatted_columns(dataset: Dataset) -> list[str]:
    columns = dataset.format["columns"]
    if columns is None:
        columns = dataset.column_names
    return list(columns)


class InMemoryDataset(torch.utils.data.Dataset):
    """Holds all formatted columns of a Hugging Face data set as tensors.

    Reading a Hugging Face data set converts every case from Arrow to a tensor
    in every epoch. This class reads all cases once. The DataLoader calls
    __getitems__ with the indices of a whole batch, so a batch is created with
    one indexing operation. The values and the data types are the same as with
    the torch format of the Hugging Face data set.
    """

    def __init__(self, dataset: Dataset, chunk_size: int = 1024):
        torch_dataset = dataset.with_format("torch", columns=_formatted_columns(dataset))
        self.n_rows = len(dataset)
        self.data: dict[str, Any] = {}

        # Read in chunks into preallocated tensors. Reading all cases at once
        # would need the memory of the data set several times.
        for start in range(0, self.n_rows, chunk_size):
            stop = min(start + chunk_size, self.n_rows)
            chunk = torch_dataset[start:stop]
            for name, values in chunk.items():
                if start == 0:
                    if isinstance(values, torch.Tensor):
                        self.data[name] = torch.empty(
                            (self.n_rows, *values.shape[1:]), dtype=values.dtype
                        )
                    else:
                        self.data[name] = []
                target = self.data[name]
                if isinstance(target, torch.Tensor):
                    target[start:stop] = values
                else:
                    target.extend(values)

        self.column_names = list(self.data.keys())

    def add_column(self, name: str, values: torch.Tensor) -> None:
        # Adds a column without copying the other columns
        if values.size(0) != self.n_rows:
            raise ValueError(
                f"Column {name!r} has {values.size(0)} rows, the data set has {self.n_rows}."
            )
        self.data[name] = values
        self.column_names = list(self.data.keys())

    def __len__(self) -> int:
        return self.n_rows

    def __getitems__(self, indices: list[int]) -> dict[str, Any]:
        idx = torch.as_tensor(indices, dtype=torch.long)
        batch = {}
        for name, values in self.data.items():
            if isinstance(values, torch.Tensor):
                batch[name] = values[idx]
            else:
                batch[name] = [values[i] for i in indices]
        return batch

    def __getitem__(self, key: int | str) -> Any:
        # A column name returns the whole column, as with a Hugging Face data set.
        if isinstance(key, str):
            return self.data[key]
        return {name: values[key] for name, values in self.data.items()}


def add_column_to_dataset(dataset: Dataset, name: str, values: np.ndarray) -> Dataset:
    """Adds a column to a Hugging Face data set and keeps it in the format.

    Without an indices mapping only the new column is added. With an indices
    mapping the data set is copied.
    """
    new_dataset = dataset.add_column(name, values)
    format_columns = new_dataset.format["columns"]
    if format_columns is not None and name not in format_columns:
        new_dataset.set_format(
            type=new_dataset.format["type"],
            columns=[*format_columns, name],
            output_all_columns=new_dataset.format["output_all_columns"],
            **new_dataset.format["format_kwargs"],
        )
    return new_dataset


def collate_prebatched(batch: dict[str, Any]) -> dict[str, Any]:
    # InMemoryDataset already returns complete batches.
    return batch


def get_collate_fn(dataset: Any):
    if isinstance(dataset, InMemoryDataset):
        return collate_prebatched
    return None


def estimate_in_memory_bytes(dataset: Dataset) -> int:
    # Size of the formatted columns as tensors, estimated from the first case.
    if len(dataset) == 0:
        return 0
    first_case = dataset.with_format("torch", columns=_formatted_columns(dataset))[0]
    bytes_per_case = 0
    for value in first_case.values():
        if isinstance(value, torch.Tensor):
            bytes_per_case += value.element_size() * value.numel()
        else:
            bytes_per_case += 64
    return bytes_per_case * len(dataset)


def get_available_memory() -> int | None:
    try:
        import psutil
    except ImportError:
        return None
    return int(psutil.virtual_memory().available)


def resolve_load_in_memory(
    mode: str,
    datasets: list[Dataset],
    ddp_use: bool,
) -> tuple[bool, str]:
    """Decides whether the data sets are loaded into memory for training.

    Returns the decision and a message explaining it.
    """
    if mode not in LOAD_IN_MEMORY_MODES:
        raise ValueError(
            f"load_in_memory must be one of {LOAD_IN_MEMORY_MODES}, not {mode!r}."
        )

    if ddp_use:
        return False, "Data sets are not loaded into memory with DDP."

    if mode == "never":
        return False, "Data sets are not loaded into memory (load_in_memory='never')."

    required = sum(estimate_in_memory_bytes(ds) for ds in datasets)
    required_gib = required / 2**30

    if mode == "always":
        return True, (
            f"Data sets are loaded into memory (load_in_memory='always', "
            f"{required_gib:.2f} GiB)."
        )

    available = get_available_memory()
    if available is None:
        return False, (
            "Data sets are not loaded into memory because the available memory "
            "cannot be determined (psutil is missing)."
        )

    available_gib = available / 2**30
    if required <= AUTO_MEMORY_SHARE * available:
        return True, (
            f"Data sets are loaded into memory ({required_gib:.2f} GiB required, "
            f"{available_gib:.2f} GiB available)."
        )
    return False, (
        f"Data sets are not loaded into memory ({required_gib:.2f} GiB required, "
        f"{available_gib:.2f} GiB available, at most {AUTO_MEMORY_SHARE:.0%} "
        "of the available memory is used)."
    )


def _is_nested_float_list(arrow_type: pa.DataType) -> bool:
    return (
        pa.types.is_list(arrow_type)
        and pa.types.is_list(arrow_type.value_type)
        and pa.types.is_floating(arrow_type.value_type.value_type)
    )


def convert_to_fixed_shape_float32(
    dataset: Dataset,
    cache_file_name: str,
    batch_size: int = 256,
) -> Dataset:
    """Stores nested float lists of fixed shape as Array2D with float32.

    Reading a column of type list<list<double>> into tensors is slow. Array2D
    with float32 halves the size and the time for reading. The torch format
    returns float32 for these columns already, so the values used for training
    do not change. Columns whose cases differ in shape are not converted.
    """
    if len(dataset) == 0:
        return dataset

    schema = dataset.data.schema
    first_case = dataset.with_format("numpy")[0]
    columns_to_convert: dict[str, tuple[int, int]] = {}
    for name in dataset.column_names:
        if not _is_nested_float_list(schema.field(name).type):
            continue
        value = np.asarray(first_case[name])
        if value.ndim == 2:
            columns_to_convert[name] = (int(value.shape[0]), int(value.shape[1]))

    if not columns_to_convert:
        return dataset

    new_features = Features(dict(dataset.features))
    for name, shape in columns_to_convert.items():
        new_features[name] = Array2D(shape=shape, dtype="float32")

    def to_float32(batch: dict[str, Any]) -> dict[str, Any]:
        return {
            name: np.asarray(batch[name], dtype=np.float32)
            for name in columns_to_convert
        }

    dataset_format = dataset.format
    try:
        converted = dataset.with_format("numpy", columns=list(columns_to_convert)).map(
            to_float32,
            batched=True,
            batch_size=batch_size,
            writer_batch_size=batch_size,
            features=new_features,
            load_from_cache_file=False,
            cache_file_name=cache_file_name,
        )
    except Exception as error:
        # For example, if the cases differ in shape. Training works without
        # the conversion, only reading is slower.
        logger.warning(
            "Data set is not converted to Array2D with float32: %s", error
        )
        return dataset
    converted.set_format(
        type=dataset_format["type"],
        columns=dataset_format["columns"],
        output_all_columns=dataset_format["output_all_columns"],
        **dataset_format["format_kwargs"],
    )
    return converted
