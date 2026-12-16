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

import torch 
from torcheval.metrics.functional import multiclass_confusion_matrix
import numpy as np
import math
import safetensors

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
  predictionloader=torch.utils.data.DataLoader(
    dataset,
    batch_size=batch_size,
    shuffle=False)

  # Results stay on the device and are moved to the cpu once at the end.
  # Moving every batch to the cpu would wait for the device in every batch.
  predictions_list=[]
  for batch in predictionloader:
    inputs=batch["input"]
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
  sampleloader=torch.utils.data.DataLoader(
    embeddings_s,
    batch_size=batch_size,
    shuffle=False)
  embeddings_list=[]
  for batch in sampleloader:
    inputs=batch["input"].to(device,dtype=dtype)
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
  predictionloader=torch.utils.data.DataLoader(
    dataset,
    batch_size=batch_size,
    shuffle=False)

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

  # Results stay on the device and are moved to the cpu once at the end.
  # Moving every batch to the cpu would wait for the device in every batch.
  predictions_list=[]
  distances_list=[]
  query_embeddings_list=[]
  for batch in predictionloader:
    inputs=batch["input"]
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


