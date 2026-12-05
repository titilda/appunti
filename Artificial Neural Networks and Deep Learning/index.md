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

## Training

Given the training data $D = \{\langle x_1, t_1\rangle, \dots, \langle x_N, t_N\rangle\}$, find $w$ such that $g(x_n | w) \sim t_n$. This is done by defining an **error function** $E(w)$ that measures the discrepancy between the predicted output and the true target values, and then minimizing it. A natural choice is the **sum of squared errors**:

$$E(w) = \sum_{n=1}^{N} (t_n - g(x_n | w))^2$$

The minimum could be found by setting $\partial E / \partial w = 0$, but closed-form solutions works only for linear models.

### Gradient descent

In case of non-linear models, the **gradient descent** algorithm is used to find a local minimum of the error function. The weights are randomly initialized and are updated iteratively in the direction of the negative gradient:

$$w^{k+1} = w^k - \eta \left.\frac{\partial E(w)}{\partial w}\right|_{w^k}$$

On non-linear models, the error function is non-convex and may have multiple local minima. Gradient descent is guaranteed to converge only to a local minimum, which depends on the starting point.

It is possible to compute the gradient in different ways, depending on how many samples are used to estimate it:

- **Batch** ($\frac{1}{N}\sum_{n=1}^{N} \frac{\partial E(x_n, w)}{\partial w}$): Use all training samples to compute the gradient. It has low variance and is highly parallel, but may be slow and not fit in memory.
- **Mini-batch** ($\frac{1}{M}\sum_{n \in \text{batch}} \frac{\partial E(x_n, w)}{\partial w}$, $M < N$): Use a small subset of training samples to compute the gradient.
- **Stochastic** ($\frac{\partial E(x_n, w)}{\partial w}$): Use a single training sample to compute the gradient. It is unbiased but has high variance.

The process can also be repeated from multiple random restarts, keeping the best result.

#### Momentum

To help avoid local minima, the **momentum** term can be added to the update rule:

$$w^{k+1} = w^k - \eta \left.\frac{\partial E}{\partial w}\right|_{w^k} - \alpha \left.\frac{\partial E}{\partial w}\right|_{w^{k-1}}$$

#### Nesterov accelerated gradient

Make a jump as in momentum, then correct with the gradient computed at the jumped position:

$$w^{k+\frac{1}{2}} = w^k - \alpha \left.\frac{\partial E}{\partial w}\right|_{w^{k-1}} \qquad w^{k+1} = w^k - \eta \left.\frac{\partial E}{\partial w}\right|_{w^{k+\frac{1}{2}}}$$

### Backpropagation

**Backpropagation** is a method to compute the gradient of the error function with respect to the weights efficiently. It uses the **chain rule** of calculus to propagate the error backward through the network, layer by layer.

It is done in two passes:

**Forward pass:** feed the input and compute (and store) the value of each factor of the derivative, including the final error.

$$g_1(x_n | w) = g_1(\sum_{j=0}^{J} w_{1j}^{(2)}\, \overbrace{h_j\underbrace{(\sum_{i=0}^{I} w_{ji}^{(1)}\, x_{i,n})}_{a_j^{(L)}}}^{z_j^{(L)}})$$

where:

- $g_1(x_n | w)$ is the output of the network for input $x_n$ and weights $w$
- $a_j^{(L)}$ is the weighted sum of inputs to the $j$-th neuron in the $L$-th layer
- $z_j^{(L)}$ is the output of the $j$-th neuron in the $L$-th layer after applying the activation function $h_j$

**Backward pass:** multiply the derivatives from the output back to the weight, then multiply by the value coming from the previous neuron

$$\frac{\partial E}{\partial w_{ji}^{(1)}} = -2 \sum_{n=1}^{N} (t_n - g_1(x_n, w))\; g_1'(x_n, w)\; w_{1j}^{(2)}\; h_j'(\sum_{i=0}^{I} w_{ji}^{(1)} x_{i,n})\; x_{i,n}$$

### Maximum likelihood estimation (MLE)

The **maximum likelihood estimation (MLE)** is a method for estimating the parameters that maximize the likelihood of observing the given data.

Given the vector of parameters $\theta = [\theta_1, \dots, \theta_p]^T$:

1. write the likelihood $L = P(\text{Data} | \theta)$
2. take the logarithm, $l = \log L$ (products become sums)
3. compute $\partial l / \partial \theta$
4. solve $\partial l / \partial \theta_i = 0$ for all $i$
5. check that $\theta^{MLE}$ is a maximum

To maximize or minimize (log-)likelihood is possible to use:

- analytical techniques
- optimization techniques (e.g. Lagrange multipliers)
- numerical techniques (e.g. gradient descent).

The target is assumed to be generated by a function $g(x_n | w)$ with additive Gaussian noise $\epsilon_n$:

$$t_n = g(x_n | w) + \epsilon_n, \quad \epsilon_n \sim \mathcal{N}(0, \sigma^2) \quad\Rightarrow\quad t_n \sim \mathcal{N}(g(x_n | w), \sigma^2)$$

#### Derivation

$$L(w) = \prod_{n=1}^{N} \frac{1}{\sqrt{2\pi}\,\sigma}\, e^{-\frac{(t_n - g(x_n|w))^2}{2\sigma^2}}$$

$$l(w) = \sum_{n=1}^{N} [\log\frac{1}{\sqrt{2\pi}\,\sigma} - \frac{1}{2\sigma^2}(t_n - g(x_n|w))^2]$$

$$\arg\max_w\, l(w) = \arg\min_w \sum_{n=1}^{N} (t_n - g(x_n | w))^2$$

#### Heteroscedastic Noise

The noise can be **homoscedastic** (constant variance) or **heteroscedastic** (variance depends on the input). In the homoscedastic case, the MLE is equivalent to minimizing the sum of squared errors.

In the heteroscedastic the training would focus on fitting the high-variance points.

In case of multiplicative noise, the error is proportional to the function value, so taking the logarithm turns the product into a sum $\tilde{t} = \ln t \sim \ln g + \ln \epsilon$.

### Classification

A classification error cannot be interpreted as Gaussian; the target is binary, so it is modelled with a **Bernoulli** distribution: $g(x_n | w) = p(t_n | x_n)$, with $t_n \in \{0,1\}$ and $t_n \sim \mathrm{Be}(g(x_n | w))$:

$$p(t | g(x|w)) = g(x|w)^{t}\,(1 - g(x|w))^{1-t}$$

$$L(w) = \prod_{n=1}^{N} g(x_n|w)^{t_n}\,(1 - g(x_n|w))^{1-t_n}$$

$$\arg\max_w l(w) = \arg\min_w [-\sum_{n=1}^{N} t_n \log g(x_n|w) + (1-t_n)\log(1 - g(x_n|w))]$$

This is the **binary cross-entropy**.

### Model Evaluation

A model can be:

- **overfitting**: it fits the training data well but fails to generalize to unseen data
- **underfitting**: it does not fit the training data well and also fails to generalize to unseen data

The training error is not a good estimate of the generalization error as the model was learned from those data making it optimistic.

It's better to evaluate the model on an **independent test set** drawn from the same distribution as the original data.

The **training dataset** is the set of all available data, which is split into:

- **training data**: used to train the model (fitting + selection). This can also be divided into:
  - **training set**: used to learn the model parameters
  - **validation set**: used to perform model selection
- **test set**: used for the final model assessment

The training process is divided into two main loops:

- **Inner loop** (parameters): fit the weights on the training set
- **Outer loop** (design): evaluate the current architecture on the validation set and adjust it (**hyperparameter tuning**)

The **hyperparameters** are the parameters that are not learned from the data but are set before training. They include: learning rate $\eta$, momentum $\alpha$, regularization strength $\gamma$, numebr of layers $L$, number of hidden neurons $J^{(l)}$ per layer, etc.

At the end of those loops, the test is used once for the final assessment.

### Cross-validation

**Cross-validation** is a technique to estimate the generalization error of a model by splitting the training data into multiple folds and using each fold as a validation set while training on the remaining folds.

There are three main variants:

- **Hold-out:** split the data into a training set and a validation set once
- **Leave-One-Out (LOOCV):** for each sample, train on all other samples and validate on the left-out sample
- **K-fold:** split the data into $K$ folds, train on $K-1$ folds and validate on the remaining fold, repeat for each fold

The generalization error is estimated as the average error across all folds:

$$\hat{e}_k = \frac{1}{|N_k|}\sum_{n_k \in N_k} E(x_{n_k} | w), \qquad \hat{E} = \frac{1}{K}\sum_{k=1}^{K} \hat{e}_k$$

Once the generalization error is estimated is it possible to:

- retrain the model on all the data
- keep the $K$ models and combine them (average / majority voting)
- average the weights (works empirically)

### Preventing Overfitting

All models are prone to overfitting. There are three main techniques to prevent overfitting:

#### Early stopping

With SGD the training error decreases (on average) as iterations $k$ grow, but at some point the network starts losing generalization.

By training on the train set and monitoring the validation error, it is possible to stop training when the validation error stops decreasing for $n$ epochs. This is called **early stopping**.

#### Weight decay

**Weight decay** is a regularization technique that penalizes large weights by adding a regularization term to the error function.

This is done by adding a Gaussian prior on the weights and performing **maximum a posteriori (MAP)** estimation instead of maximum likelihood estimation (MLE).

$$w_{MLE} = \arg\max_w P(D | w) \qquad\longrightarrow\qquad w_{MAP} = \arg\max_w P(w | D) = \arg\max_w P(D | w)\, P(w), \quad P(w) \sim \mathcal{N}(0, \sigma_w^2)$$

$$\hat{w} = \arg\max_w \prod_{n=1}^{N} \frac{1}{\sqrt{2\pi}\sigma} e^{-\frac{(t_n - g(x_n|w))^2}{2\sigma^2}} \prod_{q=1}^{Q} \frac{1}{\sqrt{2\pi}\sigma_w} e^{-\frac{w_q^2}{2\sigma_w^2}} \\ = \arg\min_w \underbrace{\sum_{n=1}^{N}(t_n - g(x_n|w))^2}_{\text{fitting}} + \gamma\underbrace{\sum_{q=1}^{Q} w_q^2}_{\text{regularization}}$$

The error functions becomes:

$$E_{\text{reg}} = E + \gamma \sum_q w_q^2$$

where $\gamma$ is a hyperparameter that controls the strength of the regularization.

#### Dropout

**Dropout** is a regularization technique that randomly switches off a fraction of the neurons during training, forcing the network to learn redundant representations and preventing co-adaptation.

Using a Bernulli distribution, each hidden unit is set to zero with probability $p_j^{(l)}$. The mask changes at every iteration, so a different sub-network is trained each time.

$$m_j^{(l)} \sim \mathrm{Be}(p_j^{(l)}), \qquad h^{(l)}(W^{(l)} h^{(l-1)} \odot m^{(l)})$$

At test time, the masks are removed and the outputs are averaged through **weight scaling**: with e.g. $p = 0.3$ about 30% of connections are missing on average during training, so the weights must be scaled to compensate.

This is similar to training an ensemble of weaker classifiers on different mini-batches, and at test time their responses are implicitly averaged.

### Vanishing gradient problem

The vanishing gradient problem occurs when the gradient of the loss function becomes very small as it is propagated backward through the layers of a deep neural network.

Sigmoid and tanh activation functions saturate for large inputs, causing their gradients to be close to zero most of the time. Since backpropagation multiplies gradients layer after layer, the gradient can vanish in the early layers.

Some better functions are:

- **ReLU**: $g(a) = \max(0, a)$ with derivative $g'(a) = \mathbb{1}_{a > 0}$
- **Leaky ReLU**: $g(a) = \begin{cases} a & a > 0 \\ 0.01 a & a \le 0 \end{cases}$ with derivative $g'(a) = \begin{cases} 1 & a > 0 \\ 0.01 & a \le 0 \end{cases}$
- **ELU**: $g(a) = \begin{cases} a & a > 0 \\ \alpha(e^{a} - 1) & a \le 0 \end{cases}$ with derivative $g'(a) = \begin{cases} 1 & a > 0 \\ \alpha e^{a} & a \le 0 \end{cases}$
- **ReLU6**: $g(a) = \min(\max(0, a), 6)$ with derivative $g'(a) = \begin{cases} 1 & 0 < a < 6 \\ 0 & \text{otherwise} \end{cases}$

These allow for faster convergence, sparse activation, and efficient gradient propagation, but may have issues like dying neurons, non differentiable points, or unbounded output.

### Weight initialization

The result of gradient descent depends on the initial weights.

A bad initialization can be:

- **Zeros:** all gradients would be zero, no learning happens
- **Big numbers:** bad idea; if unlucky, convergence can take very long
- $w \sim \mathcal{N}(0, \sigma^2 = 0.01)$: fine for small networks, problematic for deeper ones due to vanishing gradients

#### Xavier initialization

The **Xavier initialization** is a method to initialize the weights of a neural network to keep the variance of the outputs of each layer equal to the variance of its inputs.

Taking a linear neuron $h_j = \sum_{i=1}^{I} w_{ji} x_i$ with $I$ inputs, the variance of each term is:

$$\mathrm{Var}(w_{ji}x_i) = E[x_i]^2\,\mathrm{Var}(w_{ji}) + E[w_{ji}]^2\,\mathrm{Var}(x_i) + \mathrm{Var}(w_{ji})\,\mathrm{Var}(x_i)$$

With zero-mean inputs and weights this reduces to $\mathrm{Var}(w_{ji})\mathrm{Var}(x_i)$. If all $w_i$ and $x_i$ are i.i.d.:

$$\mathrm{Var}(h_j) = I \cdot \mathrm{Var}(w_i)\,\mathrm{Var}(x_i)$$

The output variance is the input variance scaled by $I \cdot \mathrm{Var}(w_i)$. Only the weights are under our control, so we want this factor to be 1:

$$w \sim \mathcal{N}(0, \tfrac{1}{n_{in}})$$

(Glorot & Bengio) Taking into account the backpropagation, we also want $n_{out}\mathrm{Var}(w) = 1$, so a compromise is:

$$w \sim \mathcal{N}(0, \tfrac{2}{n_{in} + n_{out}})$$

(He) That for ReLU, which switches off about half of the units, we have:

$$w \sim \mathcal{N}(0, \tfrac{2}{n_{in}})$$

### Batch normalization

**Batch normalization** is a technique to *standardize* the inputs of each layer to improve training speed and stability. The inputs are whitened:

- zero mean, subtracting the mean
- unit variance, dividing by the standard deviation

It is placed **after** the fully connected (or convolutional) layer and **before** the non-linearity.

Given a mini-batch $\mathcal{B} = \{x_1, \dots, x_m\}$ of size $m$, the mean and variance are computed as:

$$\mu_\mathcal{B} = \frac{1}{m}\sum_{i=1}^{m} x_i \qquad \sigma^2_\mathcal{B} = \frac{1}{m}\sum_{i=1}^{m}(x_i - \mu_\mathcal{B})^2$$

Each input is normalized and then scaled and shifted by learned parameters $\gamma$ and $\beta$:

$$\hat{x}_i = \frac{x_i - \mu_\mathcal{B}}{\sqrt{\sigma^2_\mathcal{B} + \epsilon}} \qquad y_i = \gamma\,\hat{x}_i + \beta$$

- During **training:** mean and standard deviation are computed on each mini-batch.
- During **test time:** global mean and standard deviation are used, estimated with running averages over training

## Neural Networks for sequences

When dealing with sequences, the order of the inputs matters, meaning that the output at time $t$ may depend on previous inputs.

There are five main types of sequence problems:

- **One to one:** fixed-size input, fixed-size output
- **One to many:** one input, sequence output
- **Many to one:** sequence input, one output
- **Many to many (not synced):** sequence in, sequence out, output starts after reading the input
- **Many to many (synced):** output at each input step

There are two families of models:

- **Memoryless models:** the output depends only on a fixed window of past inputs that is fed to the network
- **Models with memory:** the output depends on the entire history of past inputs, represented by a hidden state

### Memoryless models

In **memoryless models**, the output at time $t$ is a function of the current input and a fixed number of previous inputs. This can be implemented using:

- **Autoregressive:** predict the next input from previous ones using delay
- **Feed-forward:** generalize autoregressive models using non-linear hidden layers, fed with a window of past inputs

### Recurrent neural network

**Recurrent neural networks (RNNs)** are a type of neural network that can process sequences of inputs by maintaining a hidden state that captures information about previous inputs.

The **memory** is a distributed hidden layer that is updated using a non-linear transformation of the current input and the previous hidden state. The output is based on the hidden state (and possibly on the input)

The RNN can be described by the following equations:

- Output layer: $g^t(x_n | w)$
$$g^t(x_n | w) = g(\sum_{j=0}^{J} w_{1j}^{(2)}\, h_j^t(\cdot) + \sum_{b=0}^{B} v_{1b}^{(2)}\, c_b^t(\cdot))$$

- Forward layer: $h_j^t(\cdot)$
$$h_j^t(\cdot) = h_j(\sum_{i=0}^{I} w_{ji}^{(1)}\, x_{i,n}^t + \sum_{b=0}^{B} v_{jb}^{(1)}\, c_b^{t-1})$$

- Memory layer: $c_b^t(\cdot)$
$$c_b^t(\cdot) = c_b(\sum_{i=0}^{I} w_{bi}^{(1)}\, x_{i,n}^t + \sum_{b'=0}^{B} v_{bb'}^{(1)}\, c_{b'}^{t-1})$$

### Backpropagation through time

To train a recurrent neural network, the **backpropagation through time (BPTT)** algorithm is used. It is an extension of backpropagation that takes into account the temporal dependencies in the data.

1. The network is **unrolled** in time, creating a copy of the network for each time step.
2. All copies share the same weights
3. The error is computed at each time step and backpropagated through the unrolled network, updating the weights based on the accumulated gradients.
4. The weights are updated using the average of the gradients from all time steps:
$$W_B = W_B - \eta \frac{1}{U}\sum_{u=0}^{U-1}\frac{\partial E}{\partial W_B^{t-u}} \qquad V_B = V_B - \eta \frac{1}{U}\sum_{u=0}^{U-1}\frac{\partial E^t}{\partial V_B^{t-u}}$$

Due to the vanishing gradient problem, BPTT is not able to train RNNs significantly back in time, so it is common to use **truncated BPTT** with a fixed number of time steps $U$.

### Long Short-Term Memory (LSTM)

**Long Short-Term Memory (LSTM)** is a type of recurrent neural network that is designed to overcome the vanishing gradient problem by introducing a memory cell that can maintain its state over long periods of time.

This is done with a memory cell built from logistic and linear units with **multiplicative** interactions (gates):

- **Input gate**: decides whether a new value is written to the cell
$$i_t = \sigma(W_i [h_{t-1}, x_t] + b_i) \qquad \tilde{C}_t = \tanh(W_C [h_{t-1}, x_t] + b_C)$$
- **Forget gate**: decides whether the old value is kept or discarded
$$f_t = \sigma(W_f [h_{t-1}, x_t] + b_f)$$
- **Memory gate**: combines the kept state and the new value
$$C_t = f_t \cdot C_{t-1} + i_t * \tilde{C}_t$$
- **Output gate**: decides what is exposed
$$o_t = \sigma(W_o [h_{t-1}, x_t] + b_o) \qquad h_t = o_t * \tanh(C_t)$$

#### Gated Recurrent Unit (GRU)

**Gated Recurrent Unit (GRU)** is a simpler alternative to LSTM that combines the forget and input gates into a single **update gate** $z_t$, and merges the cell state and hidden state.

$$z_t = \sigma(W_z[h_{t-1}, x_t]) \qquad r_t = \sigma(W_r[h_{t-1}, x_t])$$

$$\tilde{h}_t = \tanh(W[r_t * h_{t-1}, x_t]) \qquad h_t = (1 - z_t) * h_{t-1} + z_t * \tilde{h}_t$$

### Bidirectional Architectures

In a **bidirectional** architecture, the network processes the input sequence in both directions: left-to-right and right-to-left. This allows the model to capture dependencies that might be missed by unidirectional models.

## Autoencoders

**Autoencoders** are a type of neural network that learns to **encode** the input data into a *compressed* representation and then **decode** it back to reconstruct the original input.

$$x \in \mathbb{R}^I \xrightarrow{\ enc\ } h \in \mathbb{R}^J \xrightarrow{\ dec\ } g \in \mathbb{R}^I, \qquad J \ll I$$

The goal is to minimize the reconstruction error between the input $x$ and the output $g$, while keeping a sparse representation:

$$E = \underbrace{\| g_i(x_i | w) - x_i \|^2}_{\text{reconstruction error}} + \underbrace{\lambda \sum_j |h_j(\sum_i w_{ji}^{(1)} x_i)|}_{\text{sparsity term}}$$

This can be used for:

- non-linear encoding/decoding for data compression
- non-linear dimensionality reduction (a sort of non-linear PCA)
- feature extraction/selection (e.g. in pretrained models)
- denoising and anomaly detection
- data generation (Variational AutoEncoders, VAE)

### Word embedding

A simple representation of words is a **one-hot vector**: a vector of size $\|V\|$ (the vocabulary size) with all zeros except for a single 1 at the index corresponding to the word.

All the words are **orthogonal** and the representation is **sparse**. This is not a good representation for words, as it does not capture any notion of similarity between them.

Using **word embedding**, it's possible to represent all the vocabulary words in a **continuous vector space** of much lower dimension $m$, where similar words are close to each other.

$$w \in V \rightarrow \mathbb{R}^m$$

This is done thanks to:

- **compression** (dimensionality reduction)
- **smoothing** (discrete to continuous)
- **densification** (sparse to dense)

### Language models

A **language model** is a probability distribution over sequences of words. Given a sequence of $k$ words $s_k = w_1, \dots, w_k$, the probability of the sequence is:

$$P(s_k) = \prod_{i=1}^{k} P(w_i | w_1, \dots, w_{i-1})$$

The **n-gram** model is a simple language model that assumes the probability of a word depends only on the previous $n-1$ words. It is estimated from counts and smoothed to avoid zero probabilities:

$$\hat{P}(s_k) = \prod_{i=1}^{k} P(w_i | w_{i-n+1}, \dots, w_{i-1}), \qquad \hat{P}(w_i | w_{i-n+1..i-1}) = \frac{\#(w_{i-n+1}, \dots, w_{i-1}, w_i)}{\#(w_{i-n+1}, \dots, w_{i-1})}$$

### Neural Net Language Model

**Neural Net Language Model (NNLM)** is a neural network that learns to predict the next word in a sequence given the previous words. The objective is to maximize the likelihood of the training data, which is equivalent to minimizing the negative log-likelihood:

$$E = -\log \hat{P}(w_t | w_{t-n+1} \dots w_{t-1})$$

The architecture consists of:

- **Input layer** ($(n-1) \cdot \|V\|$): $n-1$ previous words represented as one-hot vectors
- **Projection layer** ($(n-1) \cdot m$): a linear layer that maps the one-hot vectors to a lower-dimensional embedding space thanks to a weight matrix $C \in \mathbb{R}^{\|V\| \times m}$ (Equivalent to multiply the one-hot vector by $C$ to select the corresponding row)
- **Hidden layer** ($h$): a non-linear layer that captures complex relationships between the embeddings
- **Output layer** ($\|V\|$): a softmax layer that outputs a probability distribution over the vocabulary for the next word

The output of the network is a probability distribution over the vocabulary, computed using the softmax function:

$$\hat{P}(w_i = w_t | \text{context}) = \frac{e^{y_{w_i}}}{\sum_{i'} e^{y_{w_{i'}}}}, \qquad y = b + U\tanh(d + Hx)$$

where:

- $x$ is the concatenation of the context word vectors
- $H$ is the projection-to-hidden matrix
- $U$ is the hidden-to-output matrix
- $b$ and $d$ are biases

The complexity of the stochastic gradient descent (SGD) training is $O(n \cdot m + n \cdot m \cdot h + h \cdot \|V\|)$

### word2vec

**word2vec** is an evolution of NNLM that uses a simpler and shallower architecture to learn word embeddings more efficiently:

- Removes the hidden layer
- Uses a shared projection layer for all words
- Uses a context window that includes both past and future words

This reduces the complexity to $O(n \cdot m + m \cdot \log\|V\|)$.

This model have two variants:

- **Skip-gram:** predicts the surrounding words given a central word
- **Continuous Bag-of-Words (CBOW):** predicts the central word given the surrounding words

#### Regularities in the embedding space

The learned embeddings capture semantic and syntactic relationships between words. Words that are semantically similar are close in the embedding space, and certain relationships can be represented as vector arithmetic:

$$w_{king} - w_{man} + w_{woman} \cong w_{queen} \qquad w_{paris} - w_{france} + w_{italy} \cong w_{rome}$$

## Sequence to Sequence Modeling

Given an input sequence $x = (x_1, \dots, x_m)$ and a target sequence $y = (y_1, \dots, y_n)$ (e.g. translation), we want the sequence maximizing the conditional probability $P(y | x)$:

$$y^* = \arg\max_y P(y_1, \dots, y_n | x_1, \dots, x_m)$$

A model is parameterized by $\theta$ and trained on a dataset of pairs $\langle x, y\rangle$ to learn the conditional distribution $p(y | x, \theta)$.

In this case we talk about **conditional language modeling**, as we are modeling the probability of a sequence given another sequence.

### Encoder-decoder framework

The **encoder-decoder** framework is a common architecture for sequence-to-sequence tasks:

- An **encoder** processes the input sequence and produces a fixed-size context vector that summarizes the input
- A **decoder** generates the output sequence based on the context vector and its own previous outputs to generate the vector representation of the context $h$
- A **softmax** layer produces a probability distribution over the vocabulary for the next word

### Seq2Seq Training

Given a pair $\langle x, y\rangle$, at each step the model predicts $p_t = p(\cdot | y_1, \dots, y_{t-1}, x_1, \dots, x_m)$. With a one-hot target $y_t$, the cross-entropy loss is

$$\mathrm{loss}_t(p_t, y_t) = -\sum_{i=1}^{\| V\|} y_t^{(i)} \log p_t^{(i)} = -y_t^T \log(p_t)$$

Than over the sequence is:

$$-\sum_{t=0}^{n} y_t^T \log(p_t)$$

During the training the decoder takes as input the target token fron the training data, while at inference time uses it's own previous output.

#### Special tokens

There are some special tokens that are used during the training and inference of sequence-to-sequence models:

- `<PAD>`: used to pad sequences to the same length within a batch
- `<EOS>`: marks the end of a sequence, allowing the decoder to know when to stop generating
- `<UNK>`: replaces words that are not in the vocabulary, allowing the model to handle unknown words
- `<SOS>` / `<GO>`: used as the input of the first decoder step, signaling the decoder to start generating the output sequence
