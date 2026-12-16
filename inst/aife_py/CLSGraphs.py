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

"""Training and validation steps recorded as CUDA graphs.

A training step of the classifiers launches several hundred small kernels. On
the GPU, launching them takes far longer than computing them. A CUDA graph
records all kernels of one step once and launches them with a single call.

The recorded step reads its inputs from static tensors and writes its metrics
into static accumulators. Every replay therefore has to use tensors of the
same shape, so batches of a different size run eagerly.
"""

from collections.abc import Callable
from typing import Any

import torch

from .logging_utils import get_logger
from .Optimizer import get_lr_scheduler

logger = get_logger("aife_py.trainer")

# Optimizers that can update their state inside a CUDA graph (capturable=True)
STEP_GRAPH_OPTIMIZERS = ("Adam", "AdamW", "RMSprop")
# Schedulers that only change the learning rate. Cyclic also changes the
# momentum, which a graph would keep fixed.
STEP_GRAPH_SCHEDULERS = ("None", "Linear", "CosineAnnealing")
# Eager steps before recording. They create the gradients and the optimizer
# state outside the graph's memory pool.
STEP_GRAPH_WARMUP_STEPS = 3


def step_graphs_possible(
    device: torch.device,
    compile_model: bool,
    use_ddp: bool,
    use_amp: bool,
    optimizer_method: str,
    scheduler_type: str,
) -> bool:
    return (
        compile_model
        and device.type == "cuda"
        and not use_ddp
        and not use_amp
        and optimizer_method in STEP_GRAPH_OPTIMIZERS
        and scheduler_type in STEP_GRAPH_SCHEDULERS
    )


class StepGraph:
    """Runs `fn` eagerly for a few calls, records it as a CUDA graph and replays
    the graph afterwards.

    `fn` must read and write static tensors only. If recording fails, `fn` runs
    eagerly from then on.
    """

    def __init__(
        self,
        fn: Callable[[], None],
        name: str,
        warmup_steps: int = STEP_GRAPH_WARMUP_STEPS,
    ) -> None:
        self.fn = fn
        self.name = name
        self.warmup_steps = warmup_steps
        self.calls = 0
        self.graph: torch.cuda.CUDAGraph | None = None
        self.disabled = False

    def __call__(self) -> None:
        if self.graph is not None:
            self.graph.replay()
            return

        if self.disabled:
            self.fn()
            return

        if self.calls < self.warmup_steps:
            self.calls += 1
            self._run_on_side_stream()
            return

        graph = torch.cuda.CUDAGraph()
        try:
            with torch.cuda.graph(graph):
                self.fn()
        except Exception as error:
            self.disabled = True
            logger.warning(
                "Recording the %s step as a CUDA graph failed. The step runs "
                "without a graph. Reason: %s",
                self.name,
                error,
            )
            torch.cuda.synchronize()
            self.fn()
            return

        self.graph = graph
        # Recording does not execute the step
        self.graph.replay()

    def _run_on_side_stream(self) -> None:
        stream = torch.cuda.Stream()
        stream.wait_stream(torch.cuda.current_stream())
        with torch.cuda.stream(stream):
            self.fn()
        torch.cuda.current_stream().wait_stream(stream)


class ShadowLRScheduler:
    """Learning rate scheduler for an optimizer with tensor learning rates.

    A recorded optimizer step reads the learning rate from a tensor. The
    scheduler runs on float learning rates of a shadow optimizer, as without
    graphs, and writes them into these tensors without synchronizing the device.
    """

    def __init__(self, optimizer: torch.optim.Optimizer, **scheduler_args: Any) -> None:
        self.optimizer = optimizer
        self.shadow_optimizer = torch.optim.SGD(
            [
                {"params": [torch.zeros(1)], "lr": float(group["lr"])}
                for group in optimizer.param_groups
            ]
        )
        self.scheduler = get_lr_scheduler(
            optimizer=self.shadow_optimizer, **scheduler_args
        )
        self._write_lr()

    def step(self) -> None:
        if self.scheduler is not None:
            self.scheduler.step()
            self._write_lr()

    def _write_lr(self) -> None:
        for group, shadow_group in zip(
            self.optimizer.param_groups, self.shadow_optimizer.param_groups
        ):
            group["lr"].fill_(shadow_group["lr"])


def accumulate_cls_metrics(
    loss: torch.Tensor,
    logits: torch.Tensor,
    label_idx: torch.Tensor,
    total_loss: torch.Tensor,
    confusion_matrix: torch.Tensor,
    prob_confusion_matrix: torch.Tensor,
    n_nonfinite: torch.Tensor,
) -> None:
    """Adds the metrics of one batch to the accumulators without synchronizing
    the device.

    The counts in the confusion matrix are integers, so the order of the
    additions does not change them.
    """
    with torch.no_grad():
        n_classes = confusion_matrix.size(0)
        pred_idx = torch.argmax(logits, dim=1)
        cells = label_idx.to(dtype=torch.long) * n_classes + pred_idx
        confusion_matrix.view(-1).index_add_(
            0,
            cells,
            torch.ones(cells.size(0), dtype=confusion_matrix.dtype, device=cells.device),
        )
        # Row = true class, column = predicted probability
        prob_confusion_matrix.index_add_(
            0,
            label_idx.to(dtype=torch.long),
            torch.nn.functional.softmax(logits, dim=1).to(prob_confusion_matrix.dtype),
        )
        total_loss += loss
        n_nonfinite += (~torch.isfinite(loss)).to(n_nonfinite.dtype)
