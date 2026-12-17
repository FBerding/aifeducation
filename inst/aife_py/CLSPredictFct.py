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

import contextlib
import torch 
from torcheval.metrics.functional import multiclass_confusion_matrix
import numpy as np
import math
import pyarrow as pa
import safetensors

# Matmul precision used for predictions. The trainer sets "high" for the whole
# process. Setting the precision for every prediction makes the results
# independent of whether a model was trained before in the same session.
PREDICTION_MATMUL_PRECISION_CUDA="high"
PREDICTION_MATMUL_PRECISION_CPU="highest"

@contextlib.contextmanager
def prediction_matmul_precision(device):
  previous=torch.get_float32_matmul_precision()
  if device=="cuda":
    torch.set_float32_matmul_precision(PREDICTION_MATMUL_PRECISION_CUDA)
  else:
    torch.set_float32_matmul_precision(PREDICTION_MATMUL_PRECISION_CPU)
  try:
    yield
  finally:
    torch.set_float32_matmul_precision(previous)

def _read_fixed_shape_block(dataset,start,stop,column="input"):
  # Reads the cases start:stop of a list<list<float>> column directly from
  # Arrow. Returns None if the column does not have this type or if the cases
  # differ in shape.
  table=dataset.with_format("arrow",columns=[column])[start:stop]
  values=table.column(column).combine_chunks()
  # Array2D is an extension type. Its storage is a list<list<float>> column.
  if isinstance(values,pa.ExtensionArray):
    values=values.storage
  if not (pa.types.is_list(values.type) or pa.types.is_large_list(values.type)):
    return None
  inner=values.flatten()
  if not (pa.types.is_list(inner.type) or pa.types.is_large_list(inner.type)):
    return None
  if not pa.types.is_floating(inner.type.value_type):
    return None
  if values.null_count>0 or inner.null_count>0 or len(values)==0:
    return None
  outer_lengths=values.value_lengths().to_numpy(zero_copy_only=False)
  inner_lengths=inner.value_lengths().to_numpy(zero_copy_only=False)
  if outer_lengths.min()!=outer_lengths.max() or inner_lengths.min()!=inner_lengths.max():
    return None
  flat=inner.flatten()
  if flat.null_count>0:
    return None
  flat=flat.to_numpy(zero_copy_only=False)
  shape=(len(values),int(outer_lengths[0]),int(inner_lengths[0]))
  # The same conversion to float32 as the torch format of the data set
  return torch.from_numpy(flat.reshape(shape).astype(np.float32))

def iterate_input_batches(data,batch_size,column="input"):
  # Yields the inputs batch by batch as float32 tensors on the cpu.
  # data is a tensor or a Hugging Face data set. Reading a data set with a
  # DataLoader converts every case on its own. Reading whole batches from
  # Arrow gives the same values in a fraction of the time.
  if isinstance(data,torch.Tensor):
    for start in range(0,data.shape[0],batch_size):
      yield data[start:start+batch_size].to(dtype=torch.float)
    return

  n_rows=len(data)
  use_arrow=True
  for start in range(0,n_rows,batch_size):
    stop=min(start+batch_size,n_rows)
    block=None
    if use_arrow:
      try:
        block=_read_fixed_shape_block(data,start,stop,column)
      except Exception:
        block=None
      if block is None:
        use_arrow=False
    if block is None:
      block=data.with_format("torch",columns=[column])[start:stop][column]
      if not isinstance(block,torch.Tensor):
        block=torch.stack([torch.as_tensor(case) for case in block])
      block=block.to(dtype=torch.float)
    yield block

@torch.no_grad()
def TeClassifierBatchPredict(model,dataset,batch_size):
  
  device=('cuda' if torch.cuda.is_available() else 'cpu')
  
  if device=="cpu":
    dtype=torch.float
    model.to(device,dtype=dtype)
  else:
    dtype=torch.float
    model.to(device,dtype=dtype)
    
  model.eval()

  # Results stay on the device and are moved to the cpu once at the end.
  # Moving every batch to the cpu would wait for the device in every batch.
  predictions_list=[]
  with prediction_matmul_precision(device):
    for inputs in iterate_input_batches(dataset,batch_size):
      inputs = inputs.to(device,dtype=dtype)
      predictions=model(inputs,prediction_mode=True)
      predictions_list.append(predictions)

  return torch.cat(predictions_list,dim=0).to("cpu")
      
@torch.no_grad()
def TeProtoNetCalcPrototypes(model,embeddings_s,classes_s,batch_size,device,dtype):
  # Embeds the sample cases batch by batch and returns the prototypes
  # (class means of the embeddings). This is the same calculation as in the
  # eval branch of TEClassifierPrototype.forward, but the sample cases are not
  # passed through the network at once.
  class_labels=torch.unique(classes_s,sorted=True)
  sample_classes=model.recode_classes(classes_s,class_labels)
  embeddings_list=[]
  for inputs in iterate_input_batches(embeddings_s,batch_size):
    inputs=inputs.to(device,dtype=dtype)
    embeddings_list.append(model.embed(inputs))
  embeddings=torch.cat(embeddings_list,dim=0)
  prototypes=model.calc_prototypes(
    input_s=embeddings,
    classes=sample_classes,
    total_classes=class_labels.size(0))
  return prototypes

@torch.no_grad()
def TeProtoNetPredictWithPrototypes(model,input_q,prototypes,prediction_mode=True):
  # Same results as the eval branch of TEClassifierPrototype.forward with
  # classes_q=None, but with prototypes that are already computed.
  embeddings_q=model.embed(input_q)
  distances=model.metric(x=embeddings_q,prototypes=prototypes)
  logits=-distances/model.temperature()
  if prediction_mode==False:
    return logits, distances, None, embeddings_q, prototypes
  else:
    return torch.nn.functional.softmax(logits,dim=1)

@torch.no_grad()      
def TeProtoNetClassifierBatchPredict(model,dataset,batch_size,embeddings_s,classes_s,prediction_mode=True):
  
  device=('cuda' if torch.cuda.is_available() else 'cpu')
  
  if device=="cpu":
    dtype=torch.float
    model.to(device,dtype=dtype)
  else:
    dtype=torch.float
    model.to(device,dtype=dtype)
    
  model.eval()

  # Results stay on the device and are moved to the cpu once at the end.
  # Moving every batch to the cpu would wait for the device in every batch.
  predictions_list=[]
  distances_list=[]
  query_embeddings_list=[]
  with prediction_matmul_precision(device):
    # The prototypes are the same for every query batch. Compute them once
    # before the loop and not again for every batch.
    if embeddings_s is None or classes_s is None:
      current_prototypes=model.get_trained_prototypes()
    else:
      current_prototypes=TeProtoNetCalcPrototypes(
        model=model,
        embeddings_s=embeddings_s,
        classes_s=classes_s.to(device,dtype=dtype),
        batch_size=batch_size,
        device=device,
        dtype=dtype)

    for inputs in iterate_input_batches(dataset,batch_size):
      inputs = inputs.to(device,dtype=dtype)
      results=TeProtoNetPredictWithPrototypes(model=model,input_q=inputs,prototypes=current_prototypes,prediction_mode=prediction_mode)

      if prediction_mode==True:
        predictions_list.append(results)
      else:
        predictions_list.append(results[0])
        distances_list.append(results[1])
        query_embeddings_list.append(results[3])

  if prediction_mode==False:
    return (
      torch.cat(predictions_list,dim=0).to("cpu"),
      torch.cat(distances_list,dim=0).to("cpu"),
      "None",
      torch.cat(query_embeddings_list,dim=0).to("cpu"),
      current_prototypes.to("cpu"))
  else:
    return torch.cat(predictions_list,dim=0).to("cpu")


