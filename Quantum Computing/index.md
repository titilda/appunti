---
title: "Quantum Computing"
author:
  - "Andrea Oggioni"
banners:
  stub: true
---

<!-- TODO: rewatch all lectures, integrate notes (esp. with proofs and stuff not introduced in slides) -->

# Basics

In order to fully understand this document, the basics of quantum physics and dirac notation are required. A really quick overview is given. See [Quantum Physics](/Quantum%20Physics/index.html) for more details.

The **quantum state** of a **qubit** is a unitary vector denoted with $|v\rangle$.

A single qubit state can be expressed as a linear combination of an orthonormal basis, e.g.

$$
|v\rangle = a |0\rangle + b |1\rangle \mapsto \begin{pmatrix} a \\ b \end{pmatrix}
$$

where $\{ |0\rangle, |1\rangle \}$ is called the **standard basis**:

$$
|0\rangle = \begin{pmatrix} 1 \\ 0 \end{pmatrix} \in \mathbb{C}^2 \qquad |1\rangle = \begin{pmatrix} 1 \\ 0 \end{pmatrix} \in \mathbb{C}^2
$$

$a$ and $b$ are called **amplitudes** while their quare are called **probabilities**.

Another useful basis is the **Hadamard basis**:

$$
|+\rangle = \frac{1}{\sqrt{2}}\begin{pmatrix} 1 \\ 1 \end{pmatrix} \in \mathbb{C}^2 = \frac{1}{\sqrt{2}}(|0\rangle + |1\rangle) \qquad |-\rangle = \frac{1}{\sqrt{2}}\begin{pmatrix} 1 \\ -1 \end{pmatrix} \in \mathbb{C}^2 = \frac{1}{\sqrt{2}}(|0\rangle - |1\rangle)
$$

A qubit-measurment device always returns the measurement result in it's own basis. After the measurement has been performed, the qubit state collapse to the measured state.

This means that quantum mechanics allows us to perform fun party tricks like [this one](https://chem.libretexts.org/Bookshelves/Physical_and_Theoretical_Chemistry_Textbook_Maps/Quantum_Tutorials_(Rioux)/07%3A_Quantum_Optics/7.13%3A_The_Three-Polarizer_Paradox).

As we saw earlier, a qubit can be described with two complex numbers (four different real numbers): with this property, it is possible to encode lots of information (a.k.a. **prepare the state**) into a qubit amplitudes. The problem lies in the fact that it is impossible to measure them and that we cannot clone a qubit.

Two states that only differs by a **global phase factor** carry the same information.

The **Bloch sphere** is the space where all possible qubits lies.

![By <a href="//commons.wikimedia.org/w/index.php?title=User:Notezik&amp;action=edit&amp;redlink=1" class="new" title="User:Notezik (page does not exist)">Notezik</a> - <span class="int-own-work" lang="en">Own work</span>, <a href="http://creativecommons.org/publicdomain/zero/1.0/deed.en" title="Creative Commons Zero, Public Domain Dedication">CC0</a>, <a href="https://commons.wikimedia.org/w/index.php?curid=179712998">Link</a>](assets/bloch.png)

On the Bloch sphere, two orthogonal qubits are aligned on the same direction with opposite orientations. On the $z$ axis there is the standard basis, on the $x$ axis there is the Hadamard basis and on the $y$ axis there is the $\{ |i\rangle, |-i\rangle \}$ basis.

In **spherical coordinates**, a qubit can be rewritten as

$$
|v\rangle = \cos \left( \frac{\theta}{2} \right) |0\rangle + e^{i \varphi} \sin \left( \frac{\theta}{2} \right) |1\rangle
$$

# Qubit operations

State preserved by qubits can be modified with **gates**. All operations performed by gates are reversible and deterministic (except for the measurements, that are neither reversible nor deterministic).

Gates may operate either on a single qubit or on multiple ones.

Gates can be represented as matrices that left-multiplies the qubit state.

If $|v_{in}\rangle$ gets transformed into $|v_{out}\rangle$ by going through gates $G_1, G_2, \dots, G_n$, then the same exact result can be achieved by using a single gate $\hat G$ defined as

$$
\hat G = \prod_{i=n}^1 G_i
$$

## Single qubit gates

Single qubit gates, as the name implies, work on a single qubit.

::: {.callout .callout-note title="Note"}
In order to create superposition from base states, all elements of a gate must be non null.

<!-- TODO: proof -->
:::

::: {.callout .callout-note title="Note"}
A gate is always unitary, otherwise stuff breaks.

::: {.collapsible title="Proof"}
Let $U$ be a generic gate and $|x\rangle$ and $|y\rangle$ two orthonormal states.

After the application of $U$, orthonormality must be preserved, so if $|x'\rangle = U|\rangle$ and $|y'\rangle = U|y\rangle$, it must be that $\langle x'|y' \rangle = 0$ and $\langle x'|x' \rangle = \langle y'|y' \rangle = 1$.

Plugging in the definitions of $|x'\rangle$ and $|y'\rangle$, it follows that $\langle x|U^HU|y \rangle = 0$ and $\langle x|U^HU|y \rangle = 1$, which are true if and only if $U$ is unitary.
:::
:::

<!-- TODO: series and parallel configurations -->

### Identity gate

The **identity gate** is the `NOP` of quantum computers: it may look useless but will become useful when building multi-qubit gates. It is represented by

$$
I = \begin{bmatrix}
  1 & 0 \\ 0 & 1
\end{bmatrix}
$$

### Pauli-Z gate

The **Pauli-Z gate** (a.k.a. **phase flip gate**) performs a rotation around the $z$ axisby $\pi$ radians. Practically, the phase $\varphi$ of the qubit is flipped. It is represented by

$$
\sigma_Z = Z = \begin{bmatrix}
  1 & 0 \\ 0 & -1
\end{bmatrix}
$$

We notice that $Z|0\rangle = |0\rangle$ and that $Z|1\rangle = -|1\rangle$. In this last case, the $-1$ is a global phase factor (as it multiplies the entire expression) and can therefore be ignored (which is why, in single qubit systems, $Z$ is also equivalent to a `NOP`).

The eigenvectors of the $Z$ gate are the computational basis/standard basis.

### Pauli-X gate

The **Pauli-X gate** (a.k.a. **NOT gate**) performs a rotation around the $x$ axis by $\pi$ radians. Practically, the amplitudes of the qubit are flipped. It is represented by

$$
\sigma_X = X = \begin{bmatrix}
  0 & 1 \\ 1 & 0
\end{bmatrix}
$$

The eigenvectors of the $X$ gate are the Hadamard basis (two superposition states on the $x$ axis).

### Pauli-Y gate

The **Pauli-Y gate** performs a rotation around the $y$ axis by $\pi$ radians. It is represented by

$$
\sigma_Y = Y = \begin{bmatrix}
  0 & -i \\ i & 0
\end{bmatrix}
$$

The eigenvectors of $Y$ are another possible basis (consisting of two superposition states on the $y$ axis)
$$
|+i\rangle = \frac{1}{\sqrt{2}} (|0\rangle + i|1\rangle) \qquad |-i\rangle = \frac{1}{\sqrt{2}} (|0\rangle - i|1\rangle)
$$

### Phase gate

The **phase gate** performs a rotation around the $z$ axis by $\pi / 2$ radians. It is represented by

$$
S = \begin{bmatrix}
  1 & 0 \\ 0 & i
\end{bmatrix}
$$

### Hadamard gate

The **Hadamard gate** performs a rotation around the $y$ axis by $\pi / 2$ radians followed by a rotation around the $x$ axis by $\pi$ radians. It maps $|0\rangle \mapsto |+\rangle$ and $|1\rangle \mapsto |-\rangle$. It is represented by

$$
H = \frac{1}{\sqrt{2}}\begin{bmatrix}
  1 & 1 \\ 1 & -1
\end{bmatrix}
$$

The eigenstates for $H$ are

$$
|v_\pm\rangle = \frac{1}{\sqrt{4 \pm 2 \sqrt 2}} \left( \left( 1 \pm \sqrt 2 \right) |0\rangle + |1\rangle \right)
$$

::: {.collapsible title="Proof"}
Extraction of the eigenstates follows the standard procedure. The result is shaped like 

$$
v = \begin{pmatrix}
  \left(1 \pm \sqrt 2 \right) t \\ t
\end{pmatrix} \qquad \lambda = \pm 1
$$

We notice that we have one degree of freedom to fix. In order to find the value for $t$, we impose normalization, which results in the thesis.
:::

## Eigenvectors of single qubit gates.

The eigenvectors of a gate are always aligned (in the Bloch sphere) to the direction around which the rotation is applied by the same gate.

::: {.collapsible title="Proof"}
Let $U$ be a unitary such that $U|x_1\rangle = |x_1\rangle$ and $U|x_2\rangle = -|x_2\rangle$. We compute the scalar product between elements of the same side of the previous two equations.

On the left, we get $\langle x_1 | U^HU | x_2 \rangle = \langle x_1 | x_2 \rangle$, on the right we get $-\langle x_1 | x_2 \rangle$.

Both left and right products must be the same, as we started from two equalities: $\langle x_1 | x_2 \rangle = -\langle x_1 | x_2 \rangle$. This is true if and only if $|x_1\rangle$ and $|x_2\rangle$ are orthogonal, which, on the bloch sphere, corresponds to aligned and opposite vectors.
:::

## Generic rotation gates

Let $\alpha$ be an angle and $N$ the unitary, then, the general formulation of a unitary that rotates a qubit by $\alpha$ around the axis defined by the eigenvectors of $N$ is

$$
U_\alpha = e^{-i \frac{\alpha}{2}N}
$$

If $|v'\rangle = U_\alpha|v\rangle$, then, the following applies:

$$
\langle v'|v \rangle = \langle v | U_\alpha | v \rangle = \cos \alpha
$$

Let $|n_\pm\rangle$ be the eigenvectors of $N$, then $U_\alpha |n_\pm\rangle = \pm |n_\pm\rangle$.

<!-- 
::: {.collapsible title="Proof"}
We will now demonstrate the functionality of the generic rotation operator.

Every operator $N$ can be decomposed as

$$
N = n_x \sigma_x + n_y \sigma_y + n_z \sigma_z
$$

If follows that $N$ is hermitian and that $N^2 = I$  TODO: come è possibile, se la rotazione è di 3 gradi, non faccio il giro completo mai 

::: -->

<!-- TODO: 
We observe that the $X, Y, Z$ operators are special cases of this operator.

::: {.collapsible title="Proof"}
As an example, we choose to use the $X$ operator. For the other ones, the procedure is identical.

The $X$ operator is a $\pi$ rotation around the x axis. The axis is described by the eigenvectors of $X$.

$$
U_\pi = e^{-i\frac{\pi}{2}X} = e^{-i\frac{\pi}{2}} e^{\begin{bmatrix} 0 & 1 \\ 1 & 0 \end{bmatrix}}
$$

L'esponenziazione a matrice oscilla, non so dimostrare al volo. Problema del me a gennaio.

::: -->

We define $R_i(\theta)$ with $i \in \{x, y, z\}$ as a generic rotation around the specified axis.

The definitions are the following:

$$
R_x(\theta) = \begin{pmatrix}
  \cos \frac{\theta}{2} & -i \sin \frac{\theta}{2} \\
  -i \sin \frac{\theta}{2} & \cos \frac{\theta}{2}
\end{pmatrix} \qquad
R_y(\theta) = \begin{pmatrix}
  \cos \frac{\theta}{2} & -\sin \frac{\theta}{2} \\
  \sin \frac{\theta}{2} & \cos \frac{\theta}{2}
\end{pmatrix} \qquad
R_z(\theta) = \begin{pmatrix}
  e^{-i \frac{\theta}{2}} & 0 \\
  0 & e^{i \frac{\theta}{2}}
\end{pmatrix}
$$

<!-- TODO: proof -->

Those definitions can be applied in simple state preparations (i.e. the procedure of putting inputs into a quantum computer, as `int 16h` is not an option here).

<!-- TODO: esempio -> prima rec, verso la fine -->

_To be continued_

## Qubit measurement

_TODO_

## Multiple qubits

The state describing a system composed by multiple qubits can be obtained by performing the tensor product of all the qubits' states. The amplitudes associated to each base system state are associated to the probabilities of an hypotetical join mesurement of the single quibits' states. In general, the state of an $n$-qubits system is a $2^n$-dimensional complex vector.

Assume that two distinct states go through two distinct gates. The same result can be achieved by running the tensor product of the states through the tensor product of the gates.

### CNOT gate

The **CNOT** gate acts like a controlled negation on a quibit based on the value of another qubit. It is represented by

$$
CNOT = \begin{bmatrix}
  1 & 0 & 0 & 0 \\
  0 & 1 & 0 & 0 \\
  0 & 0 & 0 & 1 \\
  0 & 0 & 1 & 0
\end{bmatrix}
$$

### Generic controlled gate

More in general, a generic controlled gate $C_U$ can be represented by the matrix

$$
C_U = \begin{bmatrix}
  I & 0 \\ 0 & U
\end{bmatrix}
$$

where $I$ is the identity matrix and $U$ is the gate we want to conditionally apply.

### SWAP gate

The swap gate swaps the amplitudes of the two qubits, in the sense that terms like $a_xb_y$ becames $a_yb_x$. It is represented by

$$
SWAP = \begin{bmatrix}
  1 & 0 & 0 & 0 \\
  0 & 0 & 1 & 0 \\
  0 & 1 & 0 & 0 \\
  0 & 0 & 0 & 1
\end{bmatrix}
$$

### CCNOT gate

The CCNOT gate, also known as the Toffoli gate, is a cnot gate that flips the target qubit only when the two control qubit are high. It is represented by

$$
CCNOT = \begin{bmatrix}
  1 & 0 & 0 & 0 & 0 & 0 & 0 & 0 \\
  0 & 1 & 0 & 0 & 0 & 0 & 0 & 0 \\
  0 & 0 & 1 & 0 & 0 & 0 & 0 & 0 \\
  0 & 0 & 0 & 1 & 0 & 0 & 0 & 0 \\
  0 & 0 & 0 & 0 & 1 & 0 & 0 & 0 \\
  0 & 0 & 0 & 0 & 0 & 1 & 0 & 0 \\
  0 & 0 & 0 & 0 & 0 & 0 & 0 & 1 \\
  0 & 0 & 0 & 0 & 0 & 0 & 1 & 0
\end{bmatrix}
$$

## Universal quantum gates

A set of quantum gates is said to be **universal** if an arbitrarily complex quantum circuit can be decomposed in gates belonging to that set. The set of two-qubits gates is universal, the Toffoli + Hadamard set is also universal and so is the set composed by $R_x, R_y, R_z, CNOT$.

## Entanglement

A state is said to be **entangled** if it cannot be written as the tensor product of two or more other states (opposite of **separable states**). The number of possible separable states is negligible compared to the total number of possible quantum states.

An example of entangled states are the **Bell states** $\Phi^+, \Phi^-, \Psi^+, \Psi^-$ where

$$
|\Phi^+\rangle = \frac{|00\rangle + |11\rangle}{\sqrt{2}} \qquad |\Phi^-\rangle = \frac{|00\rangle - |11\rangle}{\sqrt{2}} \\
|\Psi^+\rangle = \frac{|01\rangle + |10\rangle}{\sqrt{2}} \qquad |\Psi^-\rangle = \frac{|01\rangle - |10\rangle}{\sqrt{2}} 
$$

Bell states are the maximally entangled 2-qubit states.

While superposition is basis dependent, entanglement is NOT.

Measurement brings the quantum state back to a separable state, therefore measurements destroy entanglement. This means that a measurement may affect more than one qubit.

Consider a generic $n \times n$ gate $U$. It can be described by $n^2$ complex parameters or $2n^2$ real ones. A gate is always unitary, therefore we must impose $U^HU = I$, which is equivalent to impose that both

- $\langle u_j | u_j \rangle = 1 \forall j \in 1, \dots, n$: gives $n$ constrints
- $\langle u_i | u_j \rangle = 0 \forall i, j \in 1, \dots, n, i \ne j$: both real and imaginary parts should be zero, therefore we get $2 {n \choose 2} = n(n-1)$ constraints

The total number of constraints is therefore $n + n(n-1) = n^2$. It follows that there are $2n^2 - n^2 = n^2$ degrees of freedom in an $n \times n$ gate.

A multi-qubit gate is said to be **entangling** if it cannot be expressed as the tensor product of multiple smaller gates.

Since an $n$-qubit gate is a $2^n \times 2^n$ matrix, which has $(2^n)^2 = 2^{2n}$ degrees of freedom, a $2$-qubit gate is a $4 \times 4$ matrix with $16$ degrees of freedom. Two $1$-qubit gates have 4 degrees of freedom each, therefore the gate coming out from their tensor product will have a total of $8$ degrees of freedom. This mismatch (8 vs. 16) tells us that there are infinitely many more entangling gates than non-entangling ones.

## Clifford gates

Let $P$ and $P'$ be Pauli gates and $U$ be a generic gate, then $U$ is called **Clifford gate** if the it holds that

$$
U^H P U = P'
$$

The Hadamard gate and the CNOT gate are examples of Clifford gates.

_In practice_, Clifford gates are special gates that maps Pauli gates into other Pauli gates. Clifford gates are important because they can be efficiently simulated on a conventional processor.

## Universal set of quantum gates

We define a **universal set of quantum gates** as a finite set of gates that can approximate any quantum circuit to arbitrary accuracy. It can be demonstrated that a universal set requires at least one non-Clifford gate.

<!-- TODO: universal set examples 04v6:50 -->

<!-- TODO: why we talking about error correction without introdictuion??? -->
Fault tolerant non-Clifford gates are difficult to implement: they cannot be applied transversally to single qubits, and requires techniques such as **state injection** and **distillation**.

**Transversally** in the previous sentence means that the same gate is applied to many qubits in parallel: assuming a logical qubit is encoded into $n$ physical qubits, a transversal gate is defined as

$$
U_L = U^{\otimes n}
$$

Only Clifford gates support transversal application: transversally applicated non-Clifford gates either translates to _undefined behavior_ (meaning that whatever happens does not resembles what the gate wants to apply) or breakage of the rror correcting structure.

The universal set that is typically implemented on real quantum machines consists of $R_x(\theta)$, $R_y(\theta)$, $R_z(\theta)$ and CNOT.

When working with logical qubits with error correction, usually, a different set is udes: H, S, CNOT and T.

# Phase kickback and Deutsch Algorithm

Deutsch algorithm uses phase as a part of the computation. Since èhase applied to a single qubit correspond to a global phase, which is physically irrelevant, we need to work in a multi-qubit context, in order to have the phase transform into a measurable relative phase.

Let $U$ be a generic unitary with $|v\rangle$ being one of its eigenstates such that $U|v\rangle = e^{i \phi}|v\rangle$, then the controlled version of $U$, we call it $C_U$, is defined as

$$
C_U = \begin{pmatrix}
  I & 0 \\ 0 & U
\end{pmatrix}
$$

We now consider this circuit:

![](assets/pkb2.png)

Performing computations we get that

$$
\begin{align*}
  C_U(H \otimes I) |0, v\rangle &= C_U \frac{1}{\sqrt 2}\left( |0, v\rangle + |1, v\rangle \right) = \frac{1}{\sqrt 2}\left( |0, v\rangle + |1\rangle \otimes e^{i \phi}|v\rangle \right) \\
  &= \frac{1}{\sqrt 2} \left( |0\rangle \otimes |v\rangle + |1\rangle \otimes e^{i \phi} |v\rangle \right) = \frac{1}{\sqrt 2} \left( |0\rangle + e^{i \phi} |1\rangle \right) |v\rangle
\end{align*}
$$

We notice that the phase created by $U$ ends up on the control qubit. Performing measurements on the first qubit reveals that, in this case, the phase has no effect on the measured values: in order to do something meaningful, we have to use the qubit to perform other stuff. Different controlled gates and states produce different outcomes.

::: {.callout .callout-note title="Remember"}
$$
U^n|v\rangle = e^{ni\phi}|v\rangle
$$
:::

::: {.callout .callout-example title="Controlled NOT"}
We use $U = X$ first on $|0, -\rangle$ and then on $|1, -\rangle$.

$$
\begin{align*}
  C_X(H \otimes I)|0, -\rangle &= C_X\frac{1}{\sqrt 2} \left( |0, -\rangle + |1, -\rangle \right) = \frac{1}{\sqrt 2} \left( |0, -\rangle - |1, -\rangle \right) = \frac{1}{\sqrt 2} \left( |0\rangle - |1\rangle \right) \otimes |-\rangle = |-, -\rangle
\end{align*}
$$

$$
\begin{align*}
  C_X(H \otimes I)|1, -\rangle &= C_X \frac{1}{\sqrt 2} \left( |0, -\rangle - |1, -\rangle \right) = \frac{1}{\sqrt 2} \left( |0, -\rangle + |1, -\rangle \right) = \frac{1}{\sqrt 2}(|0\rangle + |1\rangle) \otimes |-\rangle = |+, -\rangle
\end{align*}
$$

In both cases, we can measure the effect of the kickback by the application of an Hadamard gate on the control qubit before a measurement, which will give either 0 or 1 qith 100% probability, depending on the starting value of the qubit.

Instead of starting from $|\{0, 1\}\rangle$ as the control qubit and needing an Hadamard gate, we could have directly started with $|\{+, -\}\rangle$.

_Yes, we applid the CNOT on a qubit but ended up flipping the control instead._

If we used $|\{0, 1\}, +\rangle$, the phase kicked back would have been $+1$ (the corresponging $U$ eigenvalue), making no changes.
:::

::: {.callout .callout-example title="Controlled phase"}
In this example, we see how to kick back a phase which is not $\pm 1$, using the controlled phase gate $U = P(\phi)$ with eigenvalues $1$ and $e^{i\phi}$ for $|0\rangle$ and $|1\rangle$, respectively.

::: {.callout .callout-note title="Remember}
$P(\pi) = Z \qquad P(\pi/2) = S \qquad P(\pi/4) = S$
:::

We use $|+, 1\rangle$ as a starting state.

$$
C_{P(\phi)} |+, 1\rangle = \frac{1}{\sqrt 2} C_{P(\phi)} \left( |0, 1\rangle + |1, 1\rangle \right) = \frac{1}{\sqrt 2}\left( |0, 1\rangle + e^{i\phi}|1, 1\rangle \right) = \frac{1}{\sqrt 2}\left( |0\rangle + e^{i\phi}|1\rangle \right) \otimes |1\rangle
$$

:::

::: {.callout .callout-example title="Controlled Hadamard"}
_Prepare for trouble. And make it double._

We perform the same exact procedure as we did in the previous examples, with

$$
U = H = \frac{1}{\sqrt 2}\begin{pmatrix}
  1 & 1 \\ 1 & -1
\end{pmatrix}
$$

For the same reasons as above, we use the eigenstate associated with the negative eigenvalue:

$$
|v_-\rangle = \frac{1}{\sqrt{4 - 2\sqrt 2}}\left(\left(1 - \sqrt 2\right)|0\rangle + |1\rangle \right)
$$

As usual, we start with $|+, v_-\rangle$ as the starting state.

$$
C_H|+, v_-\rangle = \frac{1}{\sqrt 2} C_H\left( |0, v_-\rangle + |1, v_-\rangle \right) = \frac{1}{\sqrt 2}\left( |0, v_-\rangle - |1, v_-\rangle \right) = |-, v_-\rangle
$$

The same procedure we used in the controlled NOT example can then be used here to measure the kicked back phase.
:::

## Deutsch Algorithm

The Deutsch Algorithm is one of the simplest algorithms demostrating exponential speedup w.r.t. conventional computers.

We define $f : \{0, 1\}^n \to \{0, 1\}$.

We say that a $f$ is **constant** if, regardless of the input, it always returns the same value, while we say that a function is **balanced** if, for half the elements in the domain it returns $0$ and, for the other half, it returns $1$.

Deutsch Algorithm applies in contexts where $n = 1$. In such a case, we can have four possible functions $f$, described in the following table.

| Definition       | Type     |
| ---------------- | -------- |
| $f(b) = 0$       | Constant |
| $f(b) = 1$       | Constant |
| $f(b) = b$       | Balanced |
| $f(b) = \lnot b$ | Balanced |

Deutsch Algorithm can discern between a constant or balanced function by querying it only once, whereas a conventional computer needs two queries.

The idea behind Deutsch Algorithm is to exploit phase kickback to understand whether the output depends on the input (balanced function) or not (constant function).

The function needs to be implemented into the quantum circuit as an **oracle** (a black box).

Implementation of the $f$ function with $n=1$ is trivial. If needed, [this page](https://quantum.cloud.ibm.com/learning/en/courses/fundamentals-of-quantum-algorithms/quantum-query-algorithms/deutsch-algorithm) describe the entirety of the theory behind Deutch Algorithm, with the implementations of $f$. Notice how all the balanced functions have a CNOT gate, while the constant ones do not: this is the key behind the exploitation of phase kickback.

Let $U_f$ be the oracle implementing one of the $f$ functions. The implementation of Deutsch Algorithm is the following:

![Credits: [IBM](https://quantum.cloud.ibm.com/learning/en/courses/fundamentals-of-quantum-algorithms/quantum-query-algorithms/deutsch-algorithm)](./assets/Deutsch-circuit-states.svg)

The first qubit (**data qubit**) is the qubit which will experience the phase kickback, while the second (**computation qubit**) is a "buffer" one, used to effectively compute the $f$ function.

Let $|x\rangle$ be the data qubit, $|y\rangle$ be the computation qubit and $U_f$ be an oracle, then, the oracle opertion is defined as 

$$
U_f|x, y\rangle = |x, y \oplus f(x)\rangle
$$

where $\oplus$ is the addition modulo 2.

$f$ is built assuming that the computation qubit starts at zero, even it this is not the case when it is plugged in into the circuit.

Notice that the $f$ function is only used once, and it's output is never even read.

The output of the data qubit of the circuit is $0$ if the function is constant and $1$ if the function is balanced.

Given the examples above, the math behind the algorithm is trivial. Doing it yourself for a couple cases of $f$ can be really instructive.

In the general form, let $U_f$ be an oracle and $|\pi_1\rangle = |+, -\rangle$, then, in general, we can write Deutsch Algorithm as

$$
\begin{align*}
  |\pi_2\rangle &= U_f |+, -\rangle = \frac{1}{2} U_f (|00\rangle - |01\rangle + |10\rangle - |11\rangle) \\
  &= \frac{1}{2} (|0, 0 \oplus f(0)\rangle - |0, 1 \oplus f(0)\rangle + |1, 0 \oplus f(1)\rangle - |1, 1 \oplus f(1)\rangle) \\
  &= \frac{1}{2}(|0, f(0)\rangle - |0, \lnot f(0)\rangle + |1, f(1)\rangle - |1, \lnot f(1)\rangle) \\
  &= \frac{1}{2} (|0\rangle \otimes (|f(0)\rangle - |\lnot f(0)\rangle) + |1\rangle \otimes (|f(1)\rangle - |\lnot f(1)\rangle)) \\
  &\overset{(\dagger)}{=} \frac{1}{\sqrt 2} (|0, -\rangle \pm |1, -\rangle) \\
  &= |\pm, -\rangle
\end{align*}
$$

where thr $\pm$ in Equality $(\dagger)$ is $+$ if $f$ is constant and $-$ if balanced.

Another way to write the previous is the following:

$$
|\pi_2\rangle = \frac{1}{\sqrt 2} \left( (-1)^{f(0)} |0, -\rangle + (-1)^{f(1)}|1, -\rangle \right)
$$

An extension of the Deutsch Algorithm is the Deutsch-Jozsa Algorithm, which generalise the first one to work with $n \gt 1$. The idea is similar: if we are guaranteed that $f$ is either constant or balanced, if we find some kickback on the data qubits, then the function is balanced (otherwise it is constant).

While conventional processors need to query the oracle $2^{n-1} + 1$ times to understand whether it is for sure balanced or constant, a quantum computer needs to query it only once, hence the exponential speedup.

Another related algorithm is the Bernstein-Vazirani algorithm, which can extract a binary string from an oracle that performs a binary dot product between the data qubits and the string, with a single query, while a conventional computer needs $n$, where $n$ is the number of inputs.

# Limits of quantum information

Quantum computers are described by the media as wonder machines able to compute everything in matter of small time frames. They are not ungodly-powerful machines that can perform the impossible: they still have some limitations, which we will cover in this section.

## No cloning principle

The **no-cloning** principle states that it is impossible to clone one qubit into another.

Assume we could clone the state of one qubit into another: then _to be continued_.

::: {.collapsible title="Proof"}
Assume we have two qubits, $|x\rangle$ and $|0\rangle$ and that we want to copy the first into the second.

This measn that we need a cloning operator $U$ such that $U(|x\rangle |0\rangle) = |x\rangle |x\rangle$. It follows that also $U(|y\rangle |0\rangle) = |y\rangle |y\rangle$ for another arbitrary qubit $|y\rangle$.

If the previous equations are true, then also the product of the left sides should be equal to the product of the right sides:

$$
U(|x\rangle |0\rangle) \cdot U(|y\rangle |0\rangle) = \langle 0| \langle x| U^H U | 0\rangle |y\rangle = \langle 0| \langle x| y \rangle 0 \rangle = \langle 0|0 \rangle \langle x|y \rangle = \langle x|y \rangle
$$

$$
|x\rangle |x\rangle \cdot |y\rangle |y\rangle = \langle x| \langle x|y \rangle |y \rangle = \langle x|y \rangle^2
$$

This would imply that $\langle x|y \rangle = \langle x|y \rangle^2$, which, in general, does not hold (only works with $x = y$).
:::

::: {.callout .callout-note title="CNOT informal notation"}
The CNOT informal notation ($CNOT|v_A\rangle |v_B\rangle = |v_A\rangle |v_A \oplus v_B\rangle$) only works when both $|v_A\rangle$ and $|v_B\rangle$ are basis state, otherwise we could write

$$
CNOT|v_A\rangle |0\rangle = |v_A\rangle |v_A \oplus 0\rangle = |v_A\rangle |v_A\rangle
$$

effectively cloning a superposed state, in contradiction with the no-cloning principle.

_But we try to do that anyway!_

Let $|v_A\rangle = a_0 |0\rangle + a_1 |1\rangle$ and $|v_B\rangle = |0\rangle$.

We compute

$$
CNOT |v_A\rangle |v_B\rangle = CNOT \left( a_0 |00\rangle + a_1 |10\rangle \right) = a_0 |00\rangle + a_1 |11\rangle
$$

Therefore, to check that we have really copied the superposition $|v_A\rangle$ into $|v_B\rangle$, we check that

$$  
\begin{align*}
  a_0 |00\rangle + a_1 |11\rangle &= |v_A\rangle |v_A\rangle \\
  &= a_0^2 |00\rangle + a_0 a_1 |01\rangle + a_0 a_1 |10\rangle + a_1^2 |11\rangle
\end{align*}
$$

which only holds for $|v_A\rangle \in \{|0\rangle, |1\rangle\}$
:::

## No-deleting principle

<!-- TODO: 4.5v2:7 -->
<!-- In che senso "delete one of two copies of a qubit"? Nel senso che non esiste un operatore che manda allo stesso risultato due qubit diversi? -->

The **no-deleting** principle states that there is no operator that resets arbitrary qubits to a fixed state.

::: {.collapsible title="Proof"}
Assume that a deleting operator $U$ exists, therefore it would hold that $U|x\rangle = |0\rangle$ and $U|y\rangle = |0\rangle$. If those equations were true, the inner product of the LHSs would be equal to the inner product of the RHSs:

$$
\begin{align*}
  \langle x| U^H U |y \rangle &= \langle 0|0 \rangle \\
  \langle x|y \rangle = 1
\end{align*}
$$

which does not hold in general (but only if $x = y).
:::

::: {.collapsible title="Deleting?"}
_You may have issues understanding what "deleting" means here. I had too. What we are seeing here is the stuff taught us, not the "exact" no-deleting principle. For the sake of completeness, here we go briefly over the exact one._

The no-deleting principle (_exact_ edition) is the time-inverse equivalent of the no cloning theorem. It states that, given two copies of an unknown qubit, it is not possible to find an operator that deletes (_uncopies_) one of them, i.e. $\lnot \exists U \forall |\psi\rangle : U |\psi\rangle |\psi\rangle = |\psi\rangle |0\rangle$.

_The [Wikipedia Page](https://en.wikipedia.org/wiki/No-deleting_theorem) goes even more in depth, with ancilla states, quantum leftovers et similia._
:::

::: {.callout .callout-note title="Remark"}
The _juice_ is: in quantum world, you cannot create or destroy information. Most you can do is to import/export it into/outside the system.
:::

## No-signaling principle

The **no-signaling** principle states that, given a pair of entangled qubits, it is impossible to determine whether someone has measured one of the qubits, only observing the other.

_To be continued_

<!-- TODO: 4.5v2:8 -->

## Einstein-Podolsky-Rosen paradox

The **EPR** paradox states that the instantaneous collapse of a superposition of a pair of entangled qubits would violate the "no information can travel fater than light" principle.

In reality, the two observer measuring the qubits cannot know if their measurement is happening _after_ the other observer has performed it. This informationc an only travel at no more than light speed, therefore no usable information is transmitted. Both observers observe randomness, even though their observation are correlated (correlation check needs information exchange). Remember that quantum correlation depends ont he basis used to perform the observation.

_Reality is plotting against faster-than-light communication. This seems to be a structural limitation of our universe._

# Quantum fidelity

Ideal quantum computers are, as the name implies, perfect. Unfortunately, ideal quantum comptuters cannot exist. Two re the main sources of noise, preventing us to get to ideal quantum computers: gate infidelity and decoherence. Those two noise sources limit the depth of quantum algorithms.

**Gate infidelity** refers tot the fact that the physical implementations of gates do not precisely correspond to the logical version (this is particularly relevant with multi-qubit gates).

**Decoherence** is the phenomenon that consists in qubits gradually losing their quantum properties over time.

Decoherence is split into **dephasing** (phase becomes randomized) and **amplitude damping** (quantum equivalence of bit-flips).

In general, decoherence effects can be represented as a gate that modifies the state of a qubit. An error operator $E$ can always be decomposed into $I$, $X$, $Z$ and $Y$ components or into a combination of bit-flips and phase errors <!-- TODO: proof, 5:5 -->

The output of ideal quantum computers ($|y_I\rangle = U_I |x\rangle$) can be different (and usually is) from the output of a physical quantum computer ($|y_P\rangle = U_P |x\rangle$). The **fidelity** of the physical gate $U_P$ w.r.t the ideal gate $U_I$ describes mow much the physical implementation resembles the ideal one, and it is expressed as

$$
F = \left|\langle y_I | y_P \rangle \right|^2 = \left|\langle x | U_I^H U_P |x \rangle\right|^2
$$

Integrating over all possible qubits, we can derive the average fidelity:

$$
F_{avg} = \int \left| \langle x | U_I^H U_P | x \rangle \right|^2 dx = \frac{|\operatorname{Tr}\left( U_I^H U_P \right)| + d}{d(d+1)}
$$

where $d = 2^n$ and $n$ is the number of qubits affected by the gate.

Let $t_{dec}$ be the decoherence time for a qubit, $t_{gate}$ be the processing time of a gate (with $t_{gate} \ll t_{dec}$, hopefully) and $p_{gate}$ be the error probability of a gate, then 

$$
p_{gate} \approx \frac{t_{gate}}{t_{dec}} \qquad F_{gate} \approx 1 - p_{gate}
$$

$p_{gate}^{-1}$ is also called **quality ratio**. When building a quantum computer, the target for the quality ratio is usually from $10^3$ to $10^4$.

::: {.callout .callout-theorem title="Treshold theorem"}
If the quantum gate fidelity ($F_{gate}$) is above a certain threshold, then it is possible to run arbitrarily long quantum algorithms reliably, relying on quantum error corrections and fault-tolerant protocols.
:::

# Quatum transpiling

Since qubits are noisy and very prone to errors, lots of redundancy is needed. For this reason, it is not as easy as "apply this gate to those qubits", as all the redundancy (ancilla qubits) needs to be handled. Moreover, the physical implementation of gates depends on how the qubits are implemented.

The process of bringing an high level description of a quantum algorithm on a quantum computer is called **transpiling**, and it comprises four phases: **optimization** (merge gates and rearrange operations to improve efficiency), **placement** (map qubits on chip), **scheduling** (schedules gate execution) and **routing** (schedule qubit movements to execute multi-qubit gates as-qubit gates require adjacent qubits).

The **quantum execution** is the translation of gate-level instructions to signals sent to the processor.

In the placement phase, the qubits are mapped trying to minimize the manhattan distance between qubits involved in multi-qubits gates (i.e. _how many swaps should be performed to bring those qubits close together_).

Scheduling must preserve the correctness of computation. Operations can be reordered as long as data dependencies are preserved. The two most used scheduling policies are **As Soon As Possible** (ASAP, operation is scheduled to run as soon as the input data is ready) and **As Late As Possible** (ALAP, operations are scheduled to minimize the time between a qubit update and the next gate reading it, this is used to mitigate decoherency time constraints).

The routing phase of transpiling inserts swaps where needed to bring qubits close together to apply multi-qubits gates.

# QUBO problems

_Oh boy, here comes my favourite part: optimization problems!_

QUBO stands for **Quadratic Unconstrained Binary Problem**. Within a QUBO problem we need to find $x \in \{0, 1\}^n$ which minimizes the cost function:

$$
y = x^T Q x = \underbrace{\sum_i a_i x_i}_\text{Bias} + \underbrace{\sum_{i > j} q_{ij} x_i x_j}_\text{Coupler}
$$

where $n$ is the problem size and $Q$ is either upper triangular or symmetric (we denote $a_i = q_{ii}$).

QUBO formulation can encode a wide number of difficult problems. QUBO problems is a faimly of problems which can be easily solved by quantum computers. The hard part is not to solve them but, rather, encoding optimization problem into QUBO formulation.

<!-- TODO: maybe rewrite after better understanding this. -->

Assume we want to find the values for which a boolean function is true. We should design an **energy function** whose lower values correspond to the inputs which makes the function return a true value. Since QUBO solvers finds the inputs that minmizes the enrgy, they also automatically find the inputs we want. This function (which is expressed in QUBO formulation) is the function to be minimized.

If we want to work with non-binary variable, we need to approximate them, using some sort of binary encoding. A good option is the following:

$$
x \approx \sum_{k=n}^{m} 2^k x_i \qquad n, m \in \mathbb{Z}, n < m
$$

Optionally, an additional binary variable can be used to represent sign.

Since QUBO problems are _unconstrained_, in order to _suggest_ to our solver where to _not_ go, a penalty is added to the cost function: the penalty function should be zero for fesible solutions and really large for unfeasible solutions. Penalty functions usually consists of quadratic terms, scaled by a large constant. Once a solution is found, there is no guarantee that it is feasible, therefore feasibility must be checked.

The following table summarises a sample of penality functions:

| Constraint              | Penalty Function              |
| ----------------------- | ----------------------------- |
| $x_1 + x_2 \le 1$       | $x_1 x_2$                     |
| $x_1 + x_2 \ge 1$       | $1 - x_1 - x_2 + x_1 x_2$     |
| $x_1 + x_2 = 1$         | $1 - x_1 - x_2 + 2 x_1 x_2$   |
| $x_1 \le x_2$           | $x_1 - x_1 x_2$               |
| $x_1 = x_2$             | $x_1 + x_2 - 2 x_1 x_2$       |
| $x_1 + x_2 + x_3 \le 1$ | $x_1 x_2 + x_2 x_3 + x_1 x_3$ |

If more than one constraint needs to be added (which is the case, most of the time), the respective penalty functions must be summed together (optionally using weights). Examples of those penalty sum can be found in the above table (third row is sum of previous two, fifth row is the sum of the fourth and the fourth but with $x_1$ and $x_2$ swapped).

Assume we want to find a solution for

$$
\begin{align*}
  \argmin y &= x^T Q x \\
  \text{s.t.} &\ Ax = b
\end{align*}
$$

then, to impose the constraint, a general penality term is included like this:

$$
\argmin y = x^T Q x + \gamma (Ax - b)^T (Ax - b)
$$

Inequality constraints do not have an equivalent general form :-\

The $\gamma$ parameter is an hyper parameter of the problem and has to be chosen carefully: if it is too small, unfeasible solutions may be found; if otherwise it is too big, it can still lead to big swings, leading to non optimal solutions. A good idea is to start from 1 and to see what happens.

::: {.callout .callout-note title="Recap"}
The energy of a quantum system is measured through the Hamiltonian operator $H$. Eigenvalues of $H$ represents all the possible observable energy values and the corresponding eigenvectors represent the base state associated with those measurements. This is summarized by the **Time-Independent Scr&ouml;dinger Equation**:

$$
H |x\rangle = e |x\rangle
$$

Since the Hamiltonian is associeted with real observable values, it must be hermitian.

_For a more in-depth dissertation about this, refer to [Quantum Physics](../Quantum%20Physics/index.html).
:::

Remember when we mapped the function output to energies? The Hamiltonian operator is the link between QUBO and quantum computers! If we are able to map a problem to an Hamiltonian, then we will be able to build a quantum system able to solve it.

Starting from the minimization of the cost function (which is the energy function of the quantum system)

$$
\argmin E(x) = x^T Q x
$$

we map every boolean variable to a qubit ($x_i \in \{0, 1\} \longrightarrow |x_i\rangle \in \{|0\rangle, |1\rangle\}$) and the $x$ vector to a vector of $2^n$ amplitudes

$$
x = \left[ x_1, x_2, ... x_n \right]^T \in \{0, 1\}^n \longrightarrow |x\rangle = |x_1\rangle \otimes |x_2\rangle \otimes \dots \otimes |x_n\rangle \in \mathbb{C}^{2^n}
$$

Then, a $2^n \times 2^n$ Hamiltonian is defined, mapping the energies to the inputs

$$
H_Q = \sum_{x \in \{0, 1\}^n} E(x) |x\rangle \langle x|
$$

Since $H_Q$ is diagonal (and also by definition of operator), then

$$
H_Q |x\rangle = E(x) |x\rangle
$$

hence

$$
\langle x|H_Q|x \rangle = \langle x|E(x)|x \rangle = E(x) \langle x|x \rangle = E(x) = x^T Q x
$$

therefore, the minimization of $x^T Q x$ is equivalent to finding the ground state for $H_Q$.

Obviously, this is only the proof that, given the problem, there is a way to derive the Hamiltonian: building the Hamiltonian this way requires evaluation of the energy function, for each possible input. 

Other than being computationally expensive, this completely defies the usefulness of a quantum computer: since we are already evaluating the energy function for each possible input, we could just save the best input.

In practice, the method that is used, consists in deriving the Hamiltonian through the **Ising** model, which basically is a mathematical formulation describing the energy of a quantum system as a function of its qubit states.

The Ising model comes from the field of statistical mechanics, and is a mathematical model of ferromagnetism. It depends on the spin of electrons, which is a binary variable, just like the variables we are optimizing.

Let $Z_i$ be the Pauli-Z gate on the i-th qubit, then the Ising Hamiltonian is defined as

$$
H_\text{ising} = \sum_i h_i Z_i + \sum_{i \gt j} J_{ij}Z_iZ_j
$$

and can be applied to any quantum state to get the corresponding energy.

$J$ and $h$ are the Ising coefficients: they can be derived from the QUBO coefficients. <!-- TODO -->

Once we have derived the Ising Hamiltonian, there are many ways to solve the problem using a quantum computer. We could either perform a series of operation involving the implementation of the Ising Hamiltonian as a quantum circuit (which, as of today, is not possible due to the sheer numer of gates to be implemented) or use Variational Quantum Algorithms (see next section).

There is another option, which is to use quantum annealers, which are the quantum ASIC equivalent (fused into an _analog_ quivalent for quantum computers), that are purposely built only to find the ground state of Ising Hamiltonians. Quantum annealers can build the Ising Hamiltonian automatically, provided the $Q$ matrix.

# Variational Quantum Algorithm

A **Variational Quantum Algorithm** is a Variational Algorithm which exploits the interaction between a quantum computer and a classical one: the quantum part is keps as short as possible and execution so that it can be run safely, obtaining some results that will be analyzed in a classical way, before calling a quantum operation again, in an iterative fashion.

Given two qubits, if we are able to perform any arbitrary rotation, followed by a CNOT, followed by another arbitrary rotation, we are able to get to any wanted output. From the hardware point of view, rotations are really easy to implement; moreover, it is not needed to have rotation by all three axis implemented, $Z$ plus one between $X$ and $Y$ are enough.

Those properties can be exploited to build a parametrizable hardware component (a.k.a. **ansatz**) from the available hardware primitives, like the one depicted in the image below, which depicts the **Hardware Efficient Ansatz**.

<!-- TODO: non potremmo costruire dei gate compositi tipo risc vs- cisc? -->

![Kuroiwa, Kohdai & Nakagawa, Yuya. (2021). Penalty methods for a variational quantum eigensolver. Physical Review Research. 3. 10.1103/PhysRevResearch.3.013197.](assets/hea.png)

Ansatz cannot replace any gate: <!-- TODO: subtle difference, not well understood, check rec again, finishes @ ~40:29 -->

In order to have the ansatz produce the desired output state, machine learning on a classical computer is used to _learn_ the best ansatz parameters.

In this way, ansatz can be used for state preparation and for problems for which a quantum circuit does not exists yet <!-- TODO: non dobbiamo avere già la soluzione per trovare i parametri? Moreover, in che modo vengono usate per ridurre la profondità degli algoritmi? --> <!-- Assumo sostituendo pezzetti di circuito, solo che se questi funzionano su un limitato set di input, non è generalizzabile, non credo di aver capito -->

Learning the parameters for an ansatz is an optimization problem. As with any optimization problem, it is subject to a number of problems, one of which being the **Barren Plateaus**, which is equivalent to the **vanishing gradient** problem described in [Artificial Neural Networks and Deep Learning](../Artificial%20Neural%20Networks%20and%20Deep%20Learning/index.html) and is solved exactly in the same way (proper parameter initialization, suitable ansatz and efficient optimizer).

## Variational Quantum Eigensolver

Variational Quantum Eigensolvers (VQEs) are used to find the smaller eigenvalue that satisfies the time-independent Schr&ouml;dinger equation. Those kind of computers are used to solve QUBO problems.

Let $|\psi\rangle = |\psi(\theta)\rangle$ be the output of a parametrized ansatz parametrized with parameters $\theta$.

The algorithm used in VQEs is based on the **Rayleigh-Ritz Variational Principle**, according to which

$$
\langle \psi|H|\psi \rangle \le \lambda_{min} \quad \forall \psi \in \mathbb{C}^{2^n}
$$

Moreover, there is a $|\psi_{min}\rangle$ s.t. $\langle \psi_{min}|H|\psi_{min} \rangle = \lambda_{min}$, therefore finding $|\psi_{min}\rangle$ is equivalent to finding the minimum eigenvalue for $H$.

The VQE iteration is trivial: first a quantum state $|\psi(\theta)\rangle$ is generatated through an ansatz, then another part of the quantum circuit evaluates $\langle \psi(\theta)|H|\psi(\theta) \rangle$. This happens multiple times, in order to be able to correctly approximate $\sigma_x$, $\sigma_y$ and $\sigma_z$. Those values are sent to the classical optimizer in order to update $\theta$ and the process is repeated.

## Quantum Approximate Optimization Algorithms

Quantum Approximate Optimization Algorithms (QAOAs) are aspecial case of combinatorial optimization solvers. The idea is to have a solver able to digest problems more generic than QUBOs, with the tradeoff of losing the knowledge about the problem structure which efficient classical solvers use. We want a method that can be easily used even by people who think that an Hamiltonian is something that belongs to [Sir Lewis Hamilton](https://en.wikipedia.org/wiki/Lewis_Hamilton).

This is more like an heurostic solver: it can give a decent solution way faster than any other more precise algorithm.

In order to build a QAOA, we need a **Cost Hamiltonian** (the Hamiltonian whose ground state corresponds to the problem solution) and a **Mixer Hamiltonian** (that is used to explore the space of all possible quantum states, has to create superposition). The VQA is depicted in the following image.

![Bengtsson, A., Vikståhl, P., Warren, C., Svensson, M., Gu, X., Kockum, A. F., Krantz, P., Križan, C., Shiri, D., Svensson, I.-M., Tancredi, G., Johansson, G., Delsing, P., Ferrini, G., & Bylander, J. (2020). Improved Success Probability with Greater Circuit Depth for the Quantum Approximate Optimization Algorithm. Physical Review Applied, 14(3), 034010. https://doi.org/10.1103/PhysRevApplied.14.034010](assets/qaea.png)

Note the uniform superposition at the start.

<!-- TODO ma se abbiamo la cost, non è esattamente la stessa cosa del VQE? Mica la premessa era "questo è semplice"? -->

Any unitary can be expressed as a function of an Hamiltonian:

$$
U = e^{-i \alpha H}
$$

hence the exponents in the blocks in the image.

We denote with $H_C$ the Cost Hamiltonian ($\hat C$ in the image) and with $H_M$ the Mixer Hamiltonian ($\hat B$ in the image).

After the uniform superposition, the circuit is composed by alternating a cost operator and a mixer operator.

The cost operator is expressed as

$$
U_C(\gamma_i) = e^{-i \gamma_i H_C}
$$

and the mixing operator is expressed as

$$
U_M = e^{-i \beta_i H_M} \qquad H_M = \sum_j \sigma_X^j
$$

where $\sigma_X^j$ means that we apply the $\sigma_X$ operator to the j-th qubit (and identity to all the others). Basically, $H_M$ is an operator that applies the same rotation to all qubits in parallel.

Usually, implementation of the cost operator involves a sum of tensor products of the identity and the Pauli operators.

<!-- TODO: ma pure qui, cosa caspita prendiamo il qubo che nemmeno abbiamo risolto prima e lo usiamo come esempio per il coso che dovrebbe risolvere roba più generale del qubo? -->

Given a general QUBO problem ($\argmin y = x^T Q x$), we rewrite it, converting binary variables to spin variables, using the $s = 2x - 1$ equivalence:

$$
\argmin y = c + \sum_i S_{i,i} s_i + \sum_{j \gt i} S_{i,j} s_i s_j
$$

<!-- TODO: S==Q? Non è specificato -->
where $S$ is the coefficient matrix from the QUBO problem and $c$ is a constant.

After that, we replace the spin operator with the Pauli-Z operator, to obtain the Cost Hamiltonian: <!-- TODO: la costante che fine ha fatto??? -->

$$
H_C = \sum_i S_{i,i} \sigma_Z^i + \sum_{j \gt i} S_{i,j} \sigma_Z^i \sigma_Z^j
$$

It can be easily demnstrated that $H_C$ is diagonal and that it enumerates the energies associated to all possible states.

<!-- TODO: nella rec dice che nel QUBO abbiamo nascosto la struttura del problema. Che QAOA sia per QUBO specificamente??? -->

If the Cost Hamiltonian is really expensive to exlicitely compute, the computation of the cost unitary and the circuit is even worse. We jump straight to the pre-built ansatz structure:

1. First we apply a Z rotation to all qubits (corresponding to the diagonal terms);
2. then, for each $(i, j) : S_{i,j} \ne 0$, the circuit below is appended to the algorithm; ![](assets/rot.png)
3. finally, the Mixing Hamiltonian is appended, consisting of a layer of Z rotations, applied to all qubits.
  
<!-- TODO: questo vuol dire che la roba dellos tep 2 è riordinabile? E che non conta l'ordine in cui i pezzettini vengono appesi? -->

The final 1-layer ansats looks like this:

![](assets/ansatz.png)

_To be continued_