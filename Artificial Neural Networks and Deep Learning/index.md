---
title: Artificial Neural Networks and Deep Learning
author:
  - "Andrea Oggioni"
  - "Andrea Lunghi"
banners:
  wip: true
  styling_issues: "mermaid timeline is buggy, not known if it is on our side"
---

Computers in the 1940s were excellent at executing what the programmer specified and at fast arithmetic.

Inspired by the human brain, researchers wanted to build a parallel and fault tolerant machine that could interact with noisy data.

```mermaid
timeline TD
  title History of ML/DL
    section The beginnings
      1943 : Warren McCullog and Walter Harry Pitts proposed the Treshold Logic Unit or Linear Unit.
    section First hype cycle (~1950-1970)
      1957 : The Perceptron was first invented.
      1960 : Bernard Widrow introduces the Adaptive Linear Neuron / Adaptive Linear Element
    section First Winter (~1970-1980)
    section Second hype cycle (~1980-1990)
    section Second Winter (~1990-2010)
    section Third hype cycle (~2010-present)
      2013 : MIT Technology Review puts deep learning in the top 10 breakthrough technologies list.
```

## Perceptron

A biological neuron collects charge from other neurons and fires when the charge exceeds a threshold. It can be modeled as a **Perceptron**:

```mermaid
graph LR
  X_1 --> |w_1| SUM[Σ]
  X_i --> |w_i| SUM
  X_I --> |w_I| SUM
  SUM --> Minus[-]
  X_0[1] --> |w_0| Minus
  Minus --> |h_j| Y_j[Y_j]
```

$$h_j(x | w, b) = h_j(\sum_{i=1}^{I} w_i x_i - b) = h_j(\sum_{i=0}^{I} w_i x_i) = h_j(w^T x)$$

where:

- $I$ inputs $x_i$, each with a weight $w_i$
- a bias $b$ defines the threshold and is subtracted from the sum (or absorbed into the weight vector as $w_0 = -b$ with a constant input $x_0 = 1$)
- a non-linear activation function $h_j$ turns the result into the output

The perceptron separate the input space into two half-spaces, and the hyperplane $w^T x = 0$ (or $w^T x + w_0 = 0$) is the **decision boundary**.

The distance of a point $x$ from the hyperplane is:

$$d(x) = \frac{w^T x + w_0}{\| w \|}$$

> The perceptron is able to classify linearly separable data like:
>
> - Logical OR: $h_{OR} = \begin{cases} 1 & \text{if } -\tfrac12 + x_1 + x_2 > 0 \\ 0 & \text{otherwise} \end{cases} \qquad (w_0 = -\tfrac12,\ w_1 = 1,\ w_2 = 1)$
> - Logical AND: $h_{AND} = \begin{cases} 1 & \text{if } -2 + \tfrac32 x_1 + x_2 > 0 \\ 0 & \text{otherwise} \end{cases} \qquad (w_0 = -2,\ w_1 = \tfrac32,\ w_2 = 1)$
>
> It cannot classify non-linearly separable data like XOR, which requires a non-linear boundary (e.g. by stacking layers of perceptrons) or an alternative input representation.

### Activation functions

The activation function $h_j$ is a function that drives the output of the perceptron. Common choices include:

- **Sign function:** $h_j(a) = \begin{cases} 1 & a > 0 \\ -1 & a \le 0 \end{cases}$
- **Heaveside Step function:** $h_j(a) = \begin{cases} 1 & a > 0 \\ 0 & a \le 0 \end{cases}$

To be able to train the network by gradient methods, activation functions must be differentiable, like:

- **Linear:** $h_j(a) = a$
- **Sigmoid:** $h_j(a) = \frac{1}{1 + e^{-a}}$
- **Tanh:** $h_j(a) = \frac{e^a - e^{-a}}{e^a + e^{-a}}$
- **Softmax:** $h_j(a_k) = \frac{e^{a_k}}{\sum_{k'} e^{a_{k'}}}$

### Hebbian learning

*The strength of a synapse increases according to the simultaneous activation of the relative input and the desired target.*

This can be implemented as a **Hebbian learning rule**:

$$w_i^{k+1} = w_i^k + \Delta w_i^k, \qquad \Delta w_i^k = \eta \cdot x_i^k \cdot t^k$$

where:

- $t^k$: desired output (target) at step $k$
- $x_i^k$: $i$-th input at step $k$
- $\eta$: **learning rate**, how fast the weights change
- $\Delta$: is positive (strengthen the weight) when input and target are synchronized (same sign) and negative otherwise (weaken the weight)

The algorithm performs iterate over the dataset (**epoch**) and updates the weights only for misclassified samples. It stops when an epoch produces no weight changes (all samples correctly classified).

> If the data is not linearly separable, the algorithm may never converge.

## Feed-Forward Neural Networks

**Feed-forward neural networks** are composed of multiple layers of perceptrons, where the output of one layer is the input to the next. This model allows the network to learn **non-linear decision boundaries**.

Each layer $l$ is connected to the next through weights $W^{(l)} = \{w_{ji}^{(l)}\}$, stored as a matrix of size $(J_l + 1) \times J_{l+1}$ (the $+1$ is the bias).

![Lippmann classification <br> Image from [Wikipendium](https://www.wikipendium.no/TDT4137_Cognitive_Architectures)](assets/lippmann.png)

If every neuron in layer $l$ is connected to every neuron in layer $l+1$, the network is **dense**; if some weights are set to zero, the network is **sparse**.

There are three main types of layers:

- 1 **input** layer
- $n$ **hidden** layers
- 1 **output** layer

The output of a layer is chosen based on the task:

- **Regression:** the output must span a real range, so use a linear function for the output layer.
- **Binary classification:** the output is boolean, so use either tanh or sigmoid and interpret results accordingly.
- **Multiclass classification:** use $k$ output neurons with one-hot encoding and softmax.

The hidden layers usually use non-linear differentiable functions as activation functions, like sigmoid or tanh.

### Universal approximation

*A single hidden layer feed-forward network with S-shaped activation functions can approximate any measurable function to any desired accuracy on a compact set.*

This is the **Universal Approximation Theorem** (Hornik, 1991). It guarantees that there exists a neural network that can approximate any given *useful* function. However, it does not guarantee that:

- It does not say how many neurons are needed or what the weights are
- It does not guarantee that a learning algorithm can find them
- In the worst case an exponential number of hidden units may be needed; the layer may be too large to train or generalize
- Classification requires one extra layer
