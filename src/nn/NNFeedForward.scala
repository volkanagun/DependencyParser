package nn

import torch.nn.{init, functional as F}
import torch.{Float32, Tensor, nn}


class NNFeedForward(val nIn: Int,
                    val hiddenSize: Int
                   ) extends nn.Module {


  val fc0 = register(nn.Linear(nIn, hiddenSize))
  val fc1 = register(nn.Linear(hiddenSize, 1))
  init.xavier_uniform(fc0.weight)
  init.xavier_uniform(fc1.weight)

  def apply(input: Tensor[Float32]): Tensor[Float32] = {
    val h0 = F.leaky_relu(fc0(input), negativeSlope = 0.5)
    val prediction = fc1(h0)
    val sigmoid = torch.sigmoid(prediction)
    sigmoid
  }

  def loss(input: Tensor[Float32], label: Tensor[Float32]): Tensor[Float32] = {
    val sigmoid = apply(input)
    torch.abs(sigmoid - label).mean()
  }
}
