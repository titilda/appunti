---
title: Image Analysis and Computer Vision
author:
  - "Andrea Lunghi"
---

## Camera

A camera is a plane of photosensitive elements (**pixels**, *PIcture ELements*) that convert light into an electrical signal.

### Lens model

Without anything in front of it, every pixel would receive light from every direction and the image would be a uniform blur. The **optical system** (a lens) solves this by making each pixel respond to light arriving from *one direction*.

A lens is modelled as the intersection of two spheres with radius $\rho_1$ and $\rho_2$, which origins are placed on the **optical axis**.

Two assumptions keep the maths linear:

- **Thin lens**: the light path inside the glass is negligible, so a ray hits both surfaces at the same distance $Y$ from the optical axis.
- **Small angles**: the surface normals form small angles with the optical axis, so $\sin\alpha \approx \alpha$, with

$$\alpha_1 = \frac{Y}{\rho_1}, \qquad \alpha_2 = -\frac{Y}{\rho_2}$$

#### Refraction

A ray crosses two interfaces: air to glass, then glass to air. At each interface the ray is deviated according to Snell's law:

$$n_1 \sin\theta_1 = n_2 \sin\theta_2$$

where:

- $n_1, n_2$ are the refractive indices of the two materials
- $\theta_1, \theta_2$ are the angles of incidence and refraction measured from the surface normal

With the small-angle approximation, the two refractions become (with $\theta$ the incoming angle, $\theta'$ the angle inside the glass, $\theta''$ the outgoing angle):

$$\frac{\theta - \alpha_1}{\theta' - \alpha_1} = \frac{\theta'' - \alpha_2}{\theta' - \alpha_2} = n$$

Solving for $\theta''$ gives the **deviation angle**:

$$\delta\theta = \theta'' - \theta = (n-1)\, Y (\frac{1}{\rho_1} + \frac{1}{\rho_2})$$

where $n$ is the refractive index of the lens.

#### Focal distance

All the rays parallel to each other will meet at a single point (**focal point**) after passing through the lens. The distance from the lens to this point is the **focal distance** $f$:

$$f = \frac{1}{(n-1)(\dfrac{1}{\rho_1} + \dfrac{1}{\rho_2})}$$

The focal distance depends only on the lens, not on the incoming direction. This means that all the rays from any directions converge at the same distance $f$ from the lens creating the **focal plane**. The focal plane is perpendicular to the optical axis and is located at $Z = -f$.

![Rays parallel to each other converge on the focal plane: parallel to the axis in $F$, oblique in $F'$](assets/thin-lens.drawio.svg)

### Pin-hole camera model

A point $P$ at finite distance $Z$ emits rays that are not parallel. They converge at a distance $r$ behind the lens given by the Fresnel Law:

$$\frac{1}{Z} + \frac{1}{r} = \frac{1}{f}$$

As each distance $Z$ corresponds to a different $r$, the lens can only focus on one depth at a time.

If the distance $Z(P)$ is much larger than the lens aperture $a$ ($Z(P) \gg a$), the rays from $P$ are effectively parallel and the ray will hit the image plane at a fixed position $f$.

This model is called **pin-hole camera** and represent the lens as a single point (the **center of projection** O).

With this all the rays from $P = (X, Y, Z)$ pass through O and hit the image plane at a single point $p = (x, y)$ at position:

$$x = f\,\frac{X}{Z}, \qquad y = f\,\frac{Y}{Z}$$

![Pin-hole model: similar triangles give the projection of $P$ on the image plane](assets/pinhole.drawio.svg)

## 2D Geometry

Mapping a 3D scene onto a 2D image plane is a non-linear process.

It's possible to describe the 2D geometry of the scene and of the image using **homogeneous coordinates**.

### Point

A point in homogeneous coordinates is a vector in $x: \mathbb{R}^3 \setminus \{(0,0,0)^T\}$ with 3 coordinates $(x, y, w)$. The Cartesian coordinates are recovered by dividing by $w$:

$$x = \begin{bmatrix} x \\ y \\ w \end{bmatrix} = w \begin{bmatrix} X \\ Y \\ 1 \end{bmatrix}, \qquad X = \frac{x}{w},\quad Y = \frac{y}{w}$$

This representation has 3 coordinates for 2 degrees of freedom: the independent quantities are the two ratios $x : y : w$.

#### Points at infinity

A **Point at infinity** is a point with $w = 0$. It has no Cartesian counterpart, but it is perfectly well defined in homogeneous coordinates. It represents the **direction** $[x, y]$ in the Euclidean plane.

![Each ray through the origin is a projective point; it meets the plane $w = 1$ in its Cartesian point, while rays with $w = 0$ never meet it](assets/homogeneous-coordinates.drawio.svg)

### Line

A Euclidean line $aX + bY + c = 0$ is represented in homogeneous coordinates as a vector $l: \mathbb{R}^3 \setminus \{(0,0,0)^T\}$ with 3 coordinates $(a, b, c)$.

The Cartesian equation becomes, with $X = x/w$, $Y = y/w$ and multiplying by $w$:

$$a x + b y + c w = \begin{bmatrix} a & b & c \end{bmatrix} \begin{bmatrix} x \\ y \\ w \end{bmatrix} = l^T \, x = 0$$

where:

- $(a, b)$ is the **normal** to the line (the direction is $[b, -a]$)
- $c$ is the distance from the origin along the normal
- Multiply by a factor $\lambda$ doesn't change the line

The line is represented by 3 parameters but has 2 degree of freedom, the ratios $a : b : c$.

#### Point–line duality

The line and the points are **dual** to each other, meaning that the same equation describes both of them. The duality is summarized in the following table:

| Statement | Dual |
| --- | --- |
| point | line |
| is on | goes through |
| collinear | concurrent |

#### Incidence relation

When a point $x$ is on the line $l$ (or the line $l$ goes though the point $x$) the following relation is satisfied:

$$l^Tx (= x^Tl) = 0$$

A point $x$ is **colinear** with two points $x_1$ and $x_2$ if it is on the line through them and is the solution of the linear system:

$$x = \alpha x_1 + \beta x_2$$

Dually, a line $l$ is **concurrent** with two lines $l_1$ and $l_2$ if it goes through their intersection and is the solution of the linear system:

$$l = \alpha l_1 + \beta l_2$$

#### Line at infinity

The line at infinity is the set of all points at infinity.

It is represented by the vector $l_\infty = (0, 0, \lambda)^T$.

#### Intersection

The intersection of two lines $l_1$ and $l_2$ is a point $x$ that satisfies both equations $l_1^Tx = 0$ and $l_2^Tx = 0$. This means that $x$ is orthogonal to both vectors, and can be computed as the **right null space** of the matrix formed by stacking the two line vectors:

$$x = \text{RNS}\begin{bmatrix} l_1^T \\ l_2^T \end{bmatrix} = l_1 \times l_2$$

Two parallel lines have the same normal $(a, b)$, so $l_1 = (a, b, c_1)$ and $l_2 = (a, b, c_2)$. Their intersection is the point at infinity along the direction $[b, -a]$:

$$l_1 \times l_2 = \begin{bmatrix} b \\ -a \\ 0 \end{bmatrix}$$

The dual of the intersection is the line through two points $x_1$ and $x_2$, which is the right null space of the matrix formed by stacking the two point vectors:

$$l = \text{RNS}\begin{bmatrix} x_1^T \\ x_2^T \end{bmatrix} = x_1 \times x_2$$

### Conic

A conic is the intersection of a cone with a plane and can generate:

- **ellipse**: plane cuts the cone at an angle smaller than the cone's slope
- **parabola**: plane is parallel to the cone's slope
- **hyperbola**: plane cuts both sides of the cone

A point $x$ is on a conic $C$ if it satisfies the quadratic equation:

$$x^T \, C \, x = \begin{bmatrix} x & y & w \end{bmatrix} \begin{bmatrix} a & b/2 & d/2 \\ b/2 & c & e/2 \\ d/2 & e/2 & f \end{bmatrix} \begin{bmatrix} x \\ y \\ w \end{bmatrix} = ax^2 + bxy + cy^2 + dxw + eyw + fw^2 = 0$$

The matrix $C$ is called the **conic matrix**. It is symmetric. It has 6 independent entries, but only 5 degree of freedom (the ratios $a:b:c:d:e:f$) because it is homogeneous (multiplying by a non-zero factor doesn't change the conic).

#### Line–conic intersection

Substituting a line into a quadratic equation gives a degree-2 equation, so by the fundamental theorem of algebra there are always two solutions:

- two real distinct points,
- two real coincident points (tangent line),
- two complex-conjugate points (no real intersection).

In case of interaction with the line at infinity:

- Parabola: two real coincident solutions
- Ellipse: two complex conjugate solutions
- Hyperbola: two real distinct solutions

#### Circular points

**Circular points** are two complex points at infinity that are in the intersection of each circumference:

$$I = \begin{bmatrix} 1 \\ i \\ 0 \end{bmatrix}, \qquad J = \begin{bmatrix} 1 \\ -i \\ 0 \end{bmatrix}$$

### Degenerate conics

If $\text{rank}(C) < 3$ the conic is degenerate:

- **rank 2**: $C = lm^T + ml^T$, so $x^TCx = 2(x^Tl)(m^Tx) = 0$: the points on $l$ or on $m$ (two lines).
- **rank 1**: $C = ll^T$: the line $l$ counted twice.

### Dual conics

A **dual conic** is a set of lines satisfying

$$l^T C^* l = 0$$

with $C^*$ a $3\times3$ symmetric matrix.

If $C^*$ is non-degenerate, the dual conic is the set of all the lines tangent to the conic $C = (C^*)^{-1}$

In case the conic is degenerate, the dual conic is also degenerate:

- **rank 2**: $C^* = pq^T + qp^T$: lines through $p$ or through $q$.
- **rank 1**: $C^* = pp^T$: lines through $p$, counted twice.

If the points $p$ and $q$ are the circular points $I$ and $J$, the dual conic is:

$$C^*_\infty = IJ^T + JI^T = \begin{bmatrix} 1 & 0 & 0 \\ 0 & 1 & 0 \\ 0 & 0 & 0 \end{bmatrix}$$

## Transformation

A **projective mapping** (projectivity, homography) $h: \mathbb{P}^2 \to \mathbb{P}^2$ is an invertible map between two projective planes that *preserves collinearity*.

$h$ is projective iff there is an invertible $3\times3$ matrix $H$ with $h(x) = Hx$. So projective maps are **linear in homogeneous coordinates**.

The matrix $H$ has 8 degrees of freedom as it can be scaled by $\lambda \neq 0$ without changing the map.

$$H = \begin{bmatrix} A_{11} & A_{12} & t_1 \\ A_{21} & A_{22} & t_2 \\ v_1 & v_2 & 1 \end{bmatrix}$$

> Examples:
>
> - plane-to-image mapping induced by central projection;
> - two images of the same planar scene;
> - two images of any scene taken by a camera rotating about its centre;
> - a shadow of a planar silhouette cast on the ground.

The transformation of an element from a projective plane to the other is:

- Point: $x \to Hx$
- Line: $l \to H^{-T}l$
- Conic: $C \to H^{-T} C H^{-1}$
- Dual Conic: $C^* \to H C^* H^T$

### Homography Estimation

As $H$ has 8 degree of freedom, is possible to estimate it using at least four correspondences ($x_i = H x_i$):

$$x_i^\prime \times Hx_i = \begin{bmatrix} 0^T & -w_i^\prime x_i^T & y_i^\prime x_i^T \\ w_i^\prime x_i^T & 0^T & -x_i^\prime x_i^T \\ -y_i^\prime x_i^T & x_i^\prime x_i^T & 0^T \end{bmatrix} \begin{bmatrix} h_1 \\ h_2 \\ h_3 \end{bmatrix} = 0$$

where $h_j$ are the rows of $H$. The third row is a combination of the first two.

$A_{2n\times 9}h = 0$ (n is the amount of points) has no exact solution, so it require minimizing the algebraic error:

$$h = \argmin_{h} \|Ah\|_2, \quad \|h\|_2 = 1$$

The solution is the eigenvector of $A^TA$ with the smallest eigenvalue. Using SVD, $A = UDV^T$, $h$ is the last column of $V$.

### Vanishing Points and Vanishing Line

The image of a set of parallel lines is a set of *concurrent* lines. The common point $x'_\infty$ is the image of the point at infinity of that direction and is called **Vanishing Point** ($V$).

All the vanishing point are on the **Vanishing Line (Horizon)** $l^\prime_\infty$, which is the image of the line at infinity $l_\infty$. It can be found from two vanishing points, $l^\prime_\infty = V_1 \times V_2$, and every other vanishing point is a linear combination of $V_1, V_2$ (so lies on it).

![Vanishing points of the two directions of a rectangle and the vanishing line through them](assets/vanishing-points.drawio.svg)

### Hierarchy of transformations

It's possible to classify the projective transformations according to the invariants they preserve. The more invariants are preserved, the less degrees of freedom the transformation has.

![Effect of each class of transformation on a square (dashed) and what it preserves](assets/transformation-hierarchy.drawio.svg)

#### Isometry

$$H_I = \begin{bmatrix} R_\perp & t \\ 0^T & 1 \end{bmatrix} = \begin{bmatrix} \cos\theta & -\sin\theta & t_x \\ \sin\theta & \cos\theta & t_y \\ 0 & 0 & 1 \end{bmatrix}$$

3 degrees of freedom:

- translation $t$
- rotation $\theta$.

**Invariants**: lengths, distances, areas, shape, size, and relative positions.

#### Similarity

$$H_S = \begin{bmatrix} sR_\perp & t \\ 0^T & 1 \end{bmatrix} = \begin{bmatrix} s\cos\theta & -s\sin\theta & t_x \\ s\sin\theta & s\cos\theta & t_y \\ 0 & 0 & 1 \end{bmatrix}$$

4 degrees of freedom:

- translation $t$
- rotation $\theta$
- scale $s$.

**Invariants**: ratios of lengths, angles, circular points $I, J$, shape but not size.

#### Affinity

$$H_A = \begin{bmatrix} A & t \\ 0^T & 1 \end{bmatrix} = \begin{bmatrix} a_{11} & a_{12} & t_x \\ a_{21} & a_{22} & t_y \\ 0 & 0 & 1 \end{bmatrix}$$

6 degrees of freedom:

- translation $t$
- linear transformation $A$ any $2\times 2$ rank-2 matrix (rotation, scale, shear).

**Invariants**: parallelism, ratio of lengths of parallel segments, ratio of areas, the line at infinity $l_\infty = (0,0,1)^T$.

Angles are no longer preserved.

#### Projectivity

$$H = \begin{bmatrix} A & t \\ v^T & 1 \end{bmatrix} = \begin{bmatrix} a_{11} & a_{12} & t_x \\ a_{21} & a_{22} & t_y \\ v_1 & v_2 & 1 \end{bmatrix}$$

8 degrees of freedom:

- translation $t$
- linear transformation $A$ any $2\times 2$ rank-2 matrix (rotation, scale, shear)
- vector $v$ (breaks parallelism)

**Invariants**: collinearity, incidence, order of contact (crossing, tangency, inflections), cross ratio.

> The cross ratio is the ratio of two ratios:
>
> $$\text{Cr} = \frac{c - a}{c - b} \Big/ \frac{d - a}{d - b}$$

## Rectification

The image of a scene is homography of the scene, with 8 unknown degrees of freedom. **Rectification** is the process of finding a homography $H$ that maps the image back to the scene.

The idea is to perform multiple rectifications, each one removing some of the unknowns or adding constraints.

![Stratified rectification: first the vanishing line, then the circular points](assets/rectification.drawio.svg)

### Affine rectification

The vanishing line $l^\prime_\infty$ is the image of the line at infinity $l_\infty = (0,0,1)^T$. If we apply a mapping $H_{AR}$ that sends $l^\prime_\infty$ back to $l_\infty$, obtaining an affine image.

1. Take two pairs of lines that are images of parallel lines, $\{l_1, l_2\}$ and $\{l_3, l_4\}$.
2. Find the vanishing points as the intersection of those lines: $v_1 = l_1 \times l_2$, $v_2 = l_3 \times l_4$.
3. Vanishing line: $l^\prime_\infty = v_1 \times v_2 = (a, b, c)^T$.
4. Build $H_{AR}$ such that the vanishing line is mapped to the line at infinity $H_{AR}^{-T}l^\prime_\infty = l_\infty$, that requires the last row of $H_{AR}$ to be $l^{\prime T}_\infty$ (the other are free):

$$H_{AR} = \begin{bmatrix} * & * & * \\ * & * & * \\ & l^{\prime T}_\infty \end{bmatrix} = \begin{bmatrix} 1 & 0 & 0 \\ 0 & 1 & 0 \\ a & b & c \end{bmatrix}$$

After this step we are in a affine space where parallel lines are really parallel.

#### Affine geometric version

Choose 4 points $A, B, C, D$ on two pairs of lines that should be parallel; find the homography with $A \to A$, $B \to B$, $C \to C$, $D \to D'$, where $D'$ makes the lines parallel.

To avoid noise the parallel lines shouldn't be too close or too parallel to each other.

### Shape reconstruction

In a affine image, the circular points $I, J$ are mapped to $I^\prime , J^\prime$. The circular points are invariant under similarity transformations, so if we find a mapping $H_{SR}$ that sends $I^\prime , J^\prime$ back to $I, J$, we can recover the shape of the scene.

Instead of using the abstract points $I^\prime , J^\prime$, we can use the dual conic $C^{*\prime}_\infty = I^\prime J^{\prime T} + J^\prime I^{\prime T}$ (the lines through $I^\prime $ or $J^\prime$), which carries the same information:

$$C^*_\infty = H_{SR}\, C^{*\prime}_\infty\, H_{SR}^T \quad\Longleftrightarrow\quad C^{*\prime}_\infty = H_{SR}^{-1}\, C^*_\infty\, H_{SR}^{-T}, \qquad C^*_\infty = \text{diag}(1,1,0)$$

Since $C^{*\prime}_\infty$ is symmetric, the equation can be solved with **SVD**:

$$\text{SVD}(C^{*\prime}_\infty) = U \,\text{diag}(1,1,0) \, U^T \to H_{SR} = U^T$$

With noise:

$$C^{*\prime}_\infty = U \, \text{diag}(a,b,0) \, U^T \to H_{SR} = \begin{bmatrix} 1/\sqrt{a} & 0 & 0 \\ 0 & 1/\sqrt{b} & 0 \\ 0 & 0 & 1 \end{bmatrix} U^T$$

It's possible to find $C^{*\prime}_\infty$ from the image using **geometric constraints**:

#### a. Known angles between lines

The angle between lines $l_1, l_2$ is the angle between their normals $[a_1, b_1]$ and $[a_2, b_2]$:

$$\cos\theta = \frac{a_1a_2 + b_1b_2}{\sqrt{(a_1^2 + b_1^2)(a_2^2 + b_2^2)}} = \frac{l_1^T C^*_\infty l_2}{\sqrt{(l_1^T C^*_\infty l_1)(l_2^T C^*_\infty l_2)}}$$

because $a_1a_2 + b_1b_2 = l_1^T\,\text{diag}(1,1,0)\,l_2$.

From this equation we can see that:

- A known angle gives a **non-linear** equation on $C^{*\prime}_\infty$.
- Perpendicular lines ($\cos\theta = 0$) give a **linear** one: $l^{\prime T} C^{*\prime}_\infty\, m^\prime = 0$.

The matrix $C^{*\prime}_\infty$ has 4 degrees of freedom, so we need:

- 5 linear constraints (orthogonal pairs), as the singularity is a non-linear constraint
- 2 linear constraints (orthogonal pairs) plus 2 from $l^\prime_\infty$ (which implies singularity)

#### b. Known shapes: images of circles

The images of coplanar circles are ellipses, all passing through $I^\prime $ and $J^\prime$.

Two conics intersect in 4 points, so a third one is required to resolve the ambiguity: $\{I^\prime , J^\prime\} = C_1^\prime \cap C_2^\prime \cap C_3^\prime$.

It is also possible to use circle that are not coplanar, but must be in a parallel plane to the one we want to rectify, as they share the same circular points.

#### c. A circle and the vanishing line

Given two pairs of parallel lines, we can find the vanishing line $l^\prime_\infty$.

The circular points $I^\prime , J^\prime$ are the intersection of $l^\prime_\infty$ with any conic $C^\prime$ ($\{I^\prime , J^\prime\} = l^\prime_\infty \cap C^\prime$).

#### d. Rigid planar motion

A planar rigid displacement is a pure rotation around a centre $O$ with three degrees of freedom: $X_O, Y_O, \theta$.

It is an isometry, and $I, J, O$ are invariant under the transformation that are are the eigenvectors of the homography $H$ ($He = \lambda e$).

1. Estimate $H$ between the image before and after the displacement.
2. Compute eigenvalues and eigenvectors that are proportional to $1, e^{i\theta}, e^{-i\theta}$.
3. The real eigenvalue ($1$) gives $O'$. The two complex-conjugate ones give $I^\prime , J^\prime$, and their phase is the rotation angle $\theta$.
4. $C^{*\prime}_\infty = I^\prime J^{\prime T} + J^\prime I^{\prime T}$, then SVD.

#### e. Orthogonal lines

If two lines are orthogonal in the scene, their images $l^\prime, m^\prime$ satisfy:

$$l^{\prime T} C^{*\prime}_\infty m^\prime = l^{\prime T} \begin{bmatrix} GG^T & 0 \\ 0^T & 0 \end{bmatrix} m^\prime = 0$$

As $GG^T$ is a $2\times2$ symmetric matrix, with 2 unknowns.

$$l^{\prime T}_{1:2} GG^T m^\prime_{1:2} = 0$$

$G$ can be found from its **Cholesky factorization** (or taking $G$ upper triangular). Then:

$$H_{rect} = \begin{bmatrix} G & t \\ 0^T & 1 \end{bmatrix}^{-1}$$

#### f. Geometric version

Taking 2 pairs of orthogonal lines, $\{l_1, l_2\}$ and $\{m_1, m_2\}$, such as the intersection of the second pair is on the first pair. We can take four points $A, B, C, H$ such as: $A = l_1 \cap m_1$, $B = l_1 \cap m_2$, $C = l_1 \cap l_2$, $H = m_1 \cap m_2$.

It's possible to find a homography $H$ that maps $A \to A$, $B \to B$, $C \to C^\prime$ such that the lines $l^\prime_1$ and $l^\prime_2$ are orthogonal.

Than, move $H$ along $l_1$ to $H^\prime$ such that the lines $m^\prime_1$ and $m^\prime_2$ are orthogonal **without breaking the first pair**.

The right position of $H^\prime$ is given by Euclid's theorem: triangle $ABH^\prime$ is orthogonal if $CH^\prime = \sqrt{AC\cdot CB}$.

## 3D Geometry

### 3D points

A point $(X, Y, Z)$ is represented by any non-zero multiple of a 4-vector ($\mathbb{P}^3 = \mathbb{R}^4 \setminus \{(0,0,0,0)^T\}$):

$$X = \begin{bmatrix} x \\ y \\ z \\ w \end{bmatrix}, \qquad X = \frac{x}{w}, Y = \frac{y}{w}, Z = \frac{z}{w}$$

$w = 0$ gives the **points at infinity** $(x, y, z, 0)^T$.

### Planes

A plane $ax + by + cz + d = 0$ is the vector $\pi = (a, b, c, d)^T$.

- $[a, b, c]$ is the normal direction
- $\frac{-d}{\sqrt{a^2 + b^2 + c^2}}$ is the distance from the origin.
- It has 3 degrees of freedom, the ratios $a : b : c : d$.

In a 3D space, the plane is the dual of the point.

The incidence relation between a point and a plane is:

$$\pi^T X = X^T \pi = 0$$

#### Plane at infinity

The plane at infinity is the set of all points at infinity. It is represented by the vector:

$$\pi_\infty = \lambda \begin{bmatrix} 0 \\ 0 \\ 0 \\ 1 \end{bmatrix}$$

Each plane $\pi$ has it's own line at infinity $l_\infty(\pi)$, which is the intersection of $\pi$ with $\pi_\infty$, and its own circular points $I(\pi), J(\pi)$, which are the intersection of $\pi$ with the absolute conic $\Omega_\infty$.

#### Parallel planes

The set of all planes parallel to a given plane $\pi$ is obtained by adding a multiple of the plane at infinity:

$$\pi' = \pi + \lambda\pi_\infty = (a, b, c, d + \lambda)^T$$

Changing $d$ translates the plane along its normal.

#### Intersection and joining

The intersection of three, non parallel, planes $\pi_1, \pi_2, \pi_3$ is a point $X$ that satisfies the three equations $\pi_i^TX = 0$:

$$X = \text{RNS} \begin{bmatrix} \pi_1^T \\ \pi_2^T \\ \pi_3^T \end{bmatrix}$$

The dual of the intersection is the plane through three points $X_1, X_2, X_3$, which is the right null space of the matrix formed by stacking the three point vectors:

$$\pi = \text{RNS} \begin{bmatrix} X_1^T \\ X_2^T \\ X_3^T \end{bmatrix}$$

The plane is the set of all points $X$ that are linear combinations of the three points (the **span** of the three points):

$$X = \text{span}\{X_1, X_2, X_3\} = \alpha X_1 + \beta X_2 + \gamma X_3 = \begin{bmatrix} X_1 & X_2 & X_3 \end{bmatrix} \begin{bmatrix} \alpha \\ \beta \\ \gamma \end{bmatrix} = M x$$

### 3D lines

In 3D space, lines are defined:

- Intersection of two planes: $L = \pi_1 \cap \pi_2 = \text{RNS} \begin{bmatrix} \pi_1^T \\ \pi_2^T \end{bmatrix}$.
- Span of two points: $L^* = \text{RNS} \begin{bmatrix} X_1^T \\ X_2^T \end{bmatrix}$.

### Quadrics

A quadric is the 3D analogue of a conic. A point $X$ is on a quadric $Q$ if it satisfies the quadratic equation:

$$X^T Q X = 0$$

where:

- $Q$ is a $4\times4$ symmetric matrix, called the **quadric matrix** with 9 degrees of freedom.

It can generate the following surfaces:

- **Projectively equivalent to a sphere**: sphere, ellipsoid, hyperboloid of two sheets, paraboloid.
- **Ruled quadrics**: hyperboloid of one sheet.
- **Degenerate**:
  - rank 1: repeated plane.
  - rank 2: two planes.
  - rank 3: cone.

#### Plane–quadric intersection

The intersection of a plane $X$ (in span formulation $X = Mx$) with a quadric $Q$ is a conic $C$:

$$X^T Q X = x^T M^T Q M x = x^T C x = 0$$

##### The absolute conic

The intersection of a quadric with the plane at infinity $\pi_\infty$ (where $w = 0$) is a conic $\Omega_\infty$ (the **absolute conic**) without center or radius and is the same for all the spheres:

$$x^2 + y^2 + z^2 = \begin{bmatrix} x & y & z \end{bmatrix} \begin{bmatrix} 1 & 0 & 0 \\ 0 & 1 & 0 \\ 0 & 0 & 1 \end{bmatrix} \begin{bmatrix} x \\ y \\ z \end{bmatrix} = \begin{bmatrix} x & y & z \end{bmatrix} \Omega_\infty \begin{bmatrix} x \\ y \\ z \end{bmatrix} = 0$$

### 3D cross ratio

The cross ratio can be defined on different dimensional elements as each time it's possible to reduce the dimension by cutting with a hyperplane:

- **1D**: 4 collinear points, perform cross ratio.
- **2D**: 4 coplanar concurrent lines, cut with a line to get 4 collinear points.
- **3D**: 4 coaxial planes (on same line), cut with a plane to get 4 concurrent lines.

![4 concurrent lines cut by any line give 4 points with the same cross ratio](assets/cross-ratio.drawio.svg)

## 3D transformation

A 3D transformation is a **projective mapping** $h: \mathbb{P}^3 \to \mathbb{P}'^3$ is an invertible map that preserves collinearity.

It's representable as $X^\prime = HX$ with $H$ an invertible $4\times4$ matrix with 15 degrees of freedom (can be scaled by $\lambda \neq 0$).

An homography $H$ transforms 3D elements as follows:

- Point: $X \to HX$
- Plane: $\pi \to H^{-T}\pi$
- Quadric: $Q \to H^{-T}QH^{-1}$
- Dual Quadric: $Q^* \to HQ^*H^T$

### Hierarchy of 3D transformations

In all cases $H = \begin{bmatrix} A & t \\ v ^T & v \end{bmatrix}$ with different constraints.

#### 3D Isometry

Is equivalent to a rigid displacement in 3D space.

$$H_I = \begin{bmatrix} R_\perp & t \\ 0 ^T & 1 \end{bmatrix}, \qquad R_\perp^{-1} = R_\perp^T$$

It has 6 degrees of freedom:

- 3 for translation (t)
- 3 for rotation (Euler angles)

**Invariants**: lengths, distances, areas, volume, shape, and size.

#### 3D Similarity

$$H_S = \begin{bmatrix} sR_\perp & t \\ 0 ^T & 1 \end{bmatrix}$$

It has 7 degrees of freedom:

- 3 for translation (t)
- 3 for rotation (Euler angles)
- 1 for scale (s)

**Invariants**: ratios of lengths, angles, shape (not size), the absolute conic $\Omega_\infty$, and the absolute dual quadric $Q^*_\infty$.

#### 3D Affinity

$$H_A = \begin{bmatrix} A & t \\ 0 ^T & 1 \end{bmatrix}$$

It has 11 degrees of freedom:

- 3 for translation (t)
- 9 for linear transformation (A) any $3\times 3$ rank-3 matrix (rotation, scale, shear).

**Invariants**: parallelism (of planes), ratio of parallel lengths, ratio of areas, the plane at infinity $\pi_\infty$.

#### 3D Projectivity

$$H = \begin{bmatrix} A & t \\ v ^T & 1 \end{bmatrix}$$

It has 15 degrees of freedom:

- 3 for translation (t)
- 9 for linear transformation (A) any $3\times 3$ rank-3 matrix (rotation, scale, shear)
- 3 for vector v (breaks parallelism)

**Invariants**: collinearity, incidence, order of contact (crossing, tangency, inflections), the 1D, 2D and 3D cross ratios.

## Camera Calibration

A camera perform a mapping from scene points (3D) to image points (2D):

$$u = P X = \begin{bmatrix} M & m \end{bmatrix} \begin{bmatrix} x \\ y \\ z \\ w \end{bmatrix}$$

where:

- $u$ is the image point in homogeneous coordinates $(u, v, w)^T$,
- $X$ is the 3D point in homogeneous coordinates $(x, y, z, w)^T$,
- $P$ is a $3\times 4$ matrix called **camera projection matrix**:
  - $M$ is a $3\times 3$ matrix
  - $m$ is a $3\times 1$ vector

This mapping is irreversible as the point $u$ loses the depth of the point $X$. From $u$ we can only recover the **viewing ray** such that $u = PX$ for all points $X$ on the ray.

- through the camera centre $O$, $X^\prime = O + \lambda X$;
- with direction $d = M^{-1} u$.

All the parallel lines in the scene with direction $d$ meet at the point at infinity $(d, 0)^T$, whose image is the **vanishing point** $V = P(d, 0)^T = Md$.

The ray of the vanishing point is parallel to $d$: $M^{-1} V = M^{-1} M d = d$.

### Intrinsic parameters

The intrinsic parameters are characterized by the **calibration matrix* $K$ and describe the internal geometry of the camera:

- **Principal point**: Image coordinates are measured from a reference point $o = (0, 0)$ different from the camera centre $O$, introducing an offset $c = (u_0, v_0)$
- **Focal length**: Image coordinates are in pixels with a size $k \times l$ (cm/pixel) that might have a ratio different from 1 (natural cameras have square pixels). This requires a scaling of the focal length $f$ by $k$ and $l$ ($f_x = f/k$, $f_y = f/l$).
- **Skew factor**: The axes of the image plane might not be orthogonal, introducing a skew factor $s$ (usually 0).

$$u = \begin{bmatrix} f_x & 0 & U_0 \\ 0 & f_y & V_0 \\ 0 & 0 & 1 \end{bmatrix}\begin{bmatrix} X \\ Y \\ Z \end{bmatrix} = K \begin{bmatrix} I & 0 \end{bmatrix} X_{cam}$$

### Extrinsic parameters

The extrinsic parameters are characterized by the pose of the camera:

- **Rotation**: The camera frame is rotated with respect to the world frame, described by the matrix $R$.
- **Translation**: The camera frame is translated with respect to the world frame, described by the vector $t$.

$$X_{cam} = \begin{bmatrix} R & t \\ 0 ^T & 1 \end{bmatrix} X_w$$

From which we can write the camera projection matrix as:

$$P = K \begin{bmatrix} R & t \end{bmatrix}$$

![Extrinsic parameters place the camera in the world, intrinsic parameters map the viewing ray to pixels](assets/camera-model.drawio.svg)

### Angle between two viewing rays

The angle between two rays $d_1$ and $d_2$ (where $d = (K R)^{-1} u = R^{-1}K^{-1} u$):

$$\cos \theta = \frac{d_1^T d_2}{\sqrt{(d_1^T d_1) (d_2^T d_2)}} = \frac{u_1^T \omega u_2}{\sqrt{(u_1^T \omega u_1)(u_2^T \omega u_2)}}, \qquad \omega = (K K^T)^{-1} = K^{-T}K^{-1}$$

It only depends on the intrinsic parameters $K$ and not on the extrinsic ones $R, t$.

By taking the vanishing points $v_i = KR d_i$ of two directions $d_1, d_2$, we can write the angle between them as:

$$\cos \theta = \frac{v_1^T \omega v_2}{\sqrt{(v_1^T \omega v_1)(v_2^T \omega v_2)}}$$

- If the direction are orthogonal, $\cos \theta = 0$ and we have a **linear** constraint on $\omega$: $v_1^T \omega v_2 = 0$.

$\omega$ is the **image of the absolute conic** (IAC), a symmetric $3\times 3$ matrix, obtained from the absolute conic $\Omega_\infty$ by the homography $H = KR$:

$$\Omega' = H^{-T}\Omega_\infty H^{-1} = (\underbrace{KR}_{M})^{-T}(\underbrace{KR}_{M})^{-1} = K^{-T}RR^{T}K^{-1} = K^{-T}K^{-1} = (K K^T)^{-1} = \omega$$

It's possible to find $K$ from $\omega$ using **Cholesky factorization** ($P = [M | m]$).

### Plane to Image Homography

Taking a plane $\pi$ in the scene (with axis $r_{\pi1}, r_{\pi2}$ and origin $o_\pi$) and the camera projection matrix $P$, the mapping from the plane to the image is a homography:

$$u = \underbrace{K\begin{bmatrix} r_{\pi1} & r_{\pi2} & o_\pi \end{bmatrix}}_{H} x_\pi$$

Special cases:

- **Plane at infinity**: $H = KR$ ($v_d = KRd$, $d = (KR)^{-1} v_d $).
- **Plane parallel to the image plane**: $H = K\begin{bmatrix} R_2 & o_{xy} \\ 0 ^T & 1 \end{bmatrix}$

The vectors $K^{-1}h_1$ and $K^{-1}h_2$ are orthogonal and of equal norm:

$$\begin{cases} h_1^T \omega h_2 = 0 \\ h_1^T \omega h_1 - h_2^T \omega h_2 = 0 \end{cases}$$

The homography $H$ can be estimated using the **Zhang method**, which uses three or more images of a known planar shape (e.g. a checkerboard) to find the camera calibration matrix $K$.

### Calibration methods

**known plane $\pi$ and camera centre $O$**:

- Estimate $H$ (plane to image) from the known points.
- $M_o^{-1} = \begin{bmatrix} 1 & 0 & -x_o \\ 0 & 1 & -y_o \\ 0 & 0 & -z_o \end{bmatrix}$ is the matrix that transforms point $x$ on the plane to a ray $d = M_o^{-1} x$ through the camera centre $O$.
- $M^{-1} = M_o^{-1} H^{-1}$ is the matrix that transforms point $u$ in the image to a ray $d = M^{-1} u$.
- QR-decompose $M^{-1} = R^{-1}K^{-1}$ to get $K$ and $R$.

**Rectified planar face and orthogonal vanishing points**:

- $\omega = \begin{bmatrix} a^2 & 0 & -u_o a^2 \\ * & 1 & -v_o \\ * & * & f_y^2 + a^2 u_o^2 + v_o^2 \end{bmatrix}$ has 4 unknowns ($a, f_y, u_o, v_o$), with skew null.
- For the Zhang constraints: $h_1^T \omega h_2 = 0 \,$ and $\, h_1^T \omega h_1 - h_2^T \omega h_2 = 0$.
- For the orthogonal vanishing points $v_1, v_2$: $v_i^T \omega v = 0$ and $l_\infty^\prime = v_1 \times v_2 = \omega v$.
- $K$ can be found from $\omega$ using Cholesky factorization.

### Localization

**Localization** is the process of finding the pose of a known object in the scene, given its image and the camera calibration.

#### Planar shape

Given the image $u$ of a known planar shape with known coordinates $x_\pi$ in the plane frame, it is possible to:

- Estimate the homography $H$ from the plane to the image by DLT from the known points.

Localize a known planar shape from a calibrated image: find the pose $R, o $ of the plane relative to the camera.

1. Estimate $H$ (plane to image) by DLT from the known points.
2. $\begin{bmatrix} r_1 & r_2 & o_\pi\end{bmatrix} = K^{-1}H$ (up to scale, fixed by $\|r_1\| = \|r_2\| = 1$), and $r_3 = r_1\times r_2$.

#### Non-planar points

Given the images $u_i$ of $n$ points with known 3D coordinates $ X_i$ in the world frame ($P X_i = u_i$), it is possible to find the pose $R, t$:

- if the camera is calibrated, $[R t] X_i = K^{-1} u_i$ (PnP problem)
- if the camera is uncalibrated, $P X_i = u_i$ (DLT problem)

## Multi-View Geometry

Single-view projection converts 3D points to 2D image points, which discards depth, creating ambiguity in 3D space. Multiple viewpoints break this ambiguity because viewing rays from different camera centers intersect at the 3D scene point $X$.

### Epipolar Geometry

Given two cameras with centers $C$ and $C'$ and projection matrices $P$ and $P'$, the **epipolar geometry** describes the geometric relationship between the two views.

Given the **Epipolar Plane** $\pi$ containing the 3D point $X$ and the two camera centers $C$ and $C'$, is it possible to define the following elements:

- **Baseline**: the line connecting the two camera centers $C$ and $C'$.
- **Epipoles ($e, e'$)**: intersections of the baseline with the image planes. They are equivalent of the vanishing point od the camera motion direction.
- **Epipolar lines ($l, l'$)**: intersections of an epipolar plane with the image planes.

#### Fundamental Matrix $F$

For cameras $P = [M | m]$ and $P' = [M' | m']$, the **fundamental matrix** $F$ encodes the mapping from a point $x = PX$ in the first image to its epipolar line $l'$ in the second ($l' = F x$):

$$F = [e']_\times M' M^{-1}$$

where:

- $[e']_\times$ is the **singular skew-symmetric matrix** representing the cross product with $e'$:
  $$[e']_\times = \begin{bmatrix} 0 & -e'_z & e'_y \\ e'_z & 0 & -e'_x \\ -e'_y & e'_x & 0 \end{bmatrix}$$

This matrix has rank 2 with 7 degrees of freedom with the following properties:

- **Transpose**: if $F$ corresponds to $(P, P')$, then $F^T$ corresponds to $(P', P)$, and $l = F^T x'$.
- **Null spaces**: epipoles satisfy $e'^T F = 0$ (left null space) and $F e = 0$ (right null space).
- **Estimation**: $x_i'^T F x_i = 0$ is linear in the entries of $F$, solvable with 8 point pairs (linear), 7 point pairs (non-linear), or 8+ pairs (least-squares).

#### Special Cases

When the camera performs a **pure translation**, the two epipoles coincide ($e = e' = K t$), and $F = [e']_\times$ has only **2 DoF**.

Given a point $x = Z \begin{bmatrix} x \\ y \\ 1 \end{bmatrix} = Z x_{\text{cart}}$, the point on the second image is:

$$x' = x_{\text{cart}} + \frac{K t}{Z}$$

so image points move radially toward or away from $e$, with closer objects moving faster (parallax).

When the two images are **coplanar** ($t_z = 0$), the disparity is inversely proportional to depth:

$$\frac{u - u'}{f} = \frac{b}{Z}$$

Assuming a constant velocity $v$, it's possible to estimate the **time to impact** $t_i$ of a point $X$ from its image coordinates $x, x'$, thanks to the equal cross ratio

$$\frac{t_i - \Delta t}{t_i - 0} / \frac{\infty - \Delta t}{\infty - 0} = \frac{\infty - x'}{\infty - x} / \frac{x_\infty - x'}{x_\infty - x}$$

from which we can derive:

- $t_i = \Delta t \frac{x_\infty - x_\text{cart}}{x_\text{cart} - x'_\text{cart}}$
- $Z = t_z \frac{x_\infty - x'_\text{cart}}{x'_\text{cart} - x_\text{cart}}$.

### Projective Ambiguity

For the **Projective Ambiguity Theorem**, a camera pair $(P_1, P_2)$ and $(P_1', P_2')$ have the same fundamental matrix $F_{12}$ if and only if there exists an invertible $4 \times 4$ matrix $H$ such that:
$$P_1' = P_1 H^{-1}, \qquad P_2' = P_2 H^{-1}$$

A set of images of a scene are compatible with any projective transformation $H$ of the scene, and the cameras are only determined up to a projective transformation.

In **canonical form**, the first camera is fixed to $P_1 = [I | 0]$ and the second camera $P_2$ compatible with $F$ (where $e_2$ is the left null space of $F$) is:

$$P_2 = [[e_2]_\times F + e_2 v^T \,|\, \lambda e_2]$$

## 3D Reconstruction

Given two images of a scene and the correspondences between points in the two images $\{x_1^i, x_2^i\}$, it is possible to triangulate the points into a 3D points $X_i'$ by intersecting the viewing rays from the two cameras. However, this reconstruction is only determined up to a projective transformation $H$. The goal of 3D reconstruction is to design a rectifying transformation $H_R$ so that the reconstructed points $X_i'' = H_R X_i'$ match the true scene $X_i$ up to a similarity.

The **Projective Reconstruction Theorem** guarantees that if correspondences uniquely determine the fundamental matrix $F_{12}$, any two reconstructions from those correspondences alone are projectively equivalent ($P_k' = P_k H^{-1}$, $X_i' = H X_i$), except for points lying on the baseline.

### Calibrated Reconstruction

When intrinsic matrices $K_1, K_2$ are known, it's possible to normalize image coordinates via $x_k = K_k \hat{x}_k$ to obtain normalized coordinates $\hat{x}_k = [R_{k} | t_{k}] X$.

In this way, the cameras are expressed in **canonical form** and the world frame is placed at camera 1:

- $\hat{x}_1 = [I | 0] X$
- $\hat{x}_2 = [R | t] X$

#### Essential Matrix

The **essential matrix** is the calibrated analogue of $F$:

$$E_{12} = K_2^T F_{12} K_1 = [t]_\times R$$

From which the epipolar constraint is $\hat{x}_2^T E_{12} \hat{x}_1 = 0$.

Performing the SVD of $E_{12}$ gives $E_{12} = \pm U \operatorname{diag}(1, 1, 0) V^T$, from which we can recover the possible rotations $R$:

$$R_+ = U W^T V^T, \qquad R_- = U W V^T, \qquad W = \begin{bmatrix} 0 & 1 & 0 \\ -1 & 0 & 0 \\ 0 & 0 & 1 \end{bmatrix}$$

Then the translation $t$ can be recovered from the skew-symmetric matrix $[t]_\times = \pm E_{12} R^T$.

This gives 4 possible camera configurations $(R, t)$, but only one of them places the triangulated points in front of both cameras (cheirality disambiguation).

### Uncalibrated Reconstruction

In case of uncalibrated cameras, we can only recover the scene up to a projective transformation.

First it need to perform the **projective reconstruction**:

1. Estimate the fundamental matrix $F_{12}$ from point correspondences via $x_2^{iT} F_{12} x_1^i = 0$,
2. Pick canonical cameras $P_1^0 = [I | 0]$ and $P_2^0 = [[e_2]_\times F_{12} + e_2 v^T | \lambda e_2]$,
3. Triangulate viewing rays to obtain $X_i'$.

Than it is possible to upgrade the reconstruction to affine or metric using additional information:

#### Direct Reconstruction

The **direct reconstruction** approach directly converts the projective reconstruction into a metric one by using the control points $X_{Ei}$ with known 3D coordinates of some points in the scene.

$$X_{Ei} = H X_i \quad x_i = P H^{-1} X_{Ei}$$

#### Stratified Reconstruction

**Stratified reconstruction** is a step-by-step approach to upgrade the reconstruction from projective to affine to metric.

##### Affine Reconstruction

The first step is to perform a projective reconstruction $H_\text{AR}$ that  maps the plane at infinity $\pi_\infty = (0, 0, 0, 1)^T$ onto itself.

Given the transformed plane $\pi'_\infty = (A, B, C, D)^T$ (can be computed from the vanishing points of 3 orthogonal directions), the projective transformation is:

$$H_{AR} = \begin{bmatrix} I & 0 \\ {\pi'_\infty}^T \end{bmatrix}$$

Another way is to compute $H_\infty = M_2 M_1^{-1}$ from 3 pairs of corresponding vanishing points $v_{1j} \leftrightarrow v_{2j}$ and the epipole pairs $e_1 \leftrightarrow e_2$, and set affine cameras directly to $P_1^A = [I | 0]$ and $P_2^A = [H_\infty | e_2]$.

##### Metric Reconstruction

Given the image of the absolute conic $\omega_i = (K_i K_i^T)^{-1}$ for the camera $P_i = [M_i | m_i]$, we can perform an affine reconstruction $H_\text{MR}$ that maps the absolute conic $\Omega_\infty$ onto itself. With the Cholesky factorization $A A^T = (M_i^T \omega_i M_i)^{-1}$ we can compute the affine transformation:

$$H_{MR} = \begin{bmatrix} A^{-1} & 0 \\ 0 & 1 \end{bmatrix}$$

This maps the camera $P_i$ to $P_i' = [M_i A | m_i]$, the 3D points $X$ to $X' = H X$, and the image of the absolute conic $\omega_i$ to $\omega_i' = H_\infty^{-T} \omega_i H_\infty^{-1}$.

For the special case $P_1 = [I | 0]$ with known $K$, this simplifies to $H = \operatorname{diag}(K^{-1}, 1)$.

### Self-Calibration

**Self-calibration** is the process of upgrading a projective reconstruction to a metric one without using calibration objects, by enforcing constraints on intrinsic parameters across multiple views.

Given a set of cameras $P_i = [M_i | m_i]$ with $P_1 = [I | 0]$ and unknown intrinsic parameters $K_i$, and the projective transformation $H$ that maps the projective reconstruction to a metric one, we can write $P_i' = P_i H^{-1} = [M_i H^{-1} | m_i]$ and $M_i H^{-1} = K_i R_i$.

From this, we can compute the image of the absolute conic $\omega_i = (K_i K_i^T)^{-1}$ :

$$\omega_i^* = \underbrace{(A_i - a_i p^T)}_{H_{\infty i}}\,\omega_1^*\, \underbrace{(A_i - a_i p^T)}_{H_{\infty i}}^T = \begin{bmatrix} f_x^2 + s^2 + u_o^2 & s f_y + u_o v_o & u_0 \\ s f_y + u_o v_o & f_y^2 + v_o^2 & v_0 \\ u_0 & v_0 & 1 \end{bmatrix}$$

with 8 unknowns (3 for $p$ and 5 for $\omega_1^*$).

It's possible to refine the reconstruction by enforcing minimizing the projection error across multiple views:

$$\arg\min_{P_k, X_i} \sum_{k=1}^{m} \sum_{i=1}^{n} D\!\big(x_{ki}, P_k(X_i)\big)^2$$

## Model Fitting to Noisy Image Data

We want to fit a parametric model $m = [m_1, \dots, m_h]$ (e.g., line $l$, conic $C$, homography $H$, fundamental matrix $F$) to a dataset $X = \{x_1, \dots, x_N\}$. The datum in the dataset can be of three types based on the algebraic error $f(m, x_i)$:

- **Ideal inlier**: $f(m, x_i) = 0$.
- **Noisy inlier**: the data point $x_i$ is part of the model but has been corrupted by noise; $|f(m, x_i)| < \epsilon$.
- **Outlier**: the data point $x_i$ is not part of the model; $|f(m, x_i)| \gg 0$.

### Fitting Without Outliers

When no outliers are present, it's possible to find the model that best fits the data by minimizing an an $L^k$ objective:

$$\arg\min_m J = \frac{1}{N} \sum_{i=1}^{N} |f(m, x_i)|^k$$

In the scalar case $f(m, x_i) = m - x_i$:

- **$k = 1$ (Least Sum of Modules)**: yields the **median** ($\#\{x_i > m\} = \#\{x_i < m\}$); robust to $< 50\%$ outliers.
- **$k = 2$ (Least Squares)**: yields the **mean** $m = \frac{1}{N}\sum_{i=1}^N x_i$.
- **$k = \infty$ (Min-Max)**: minimizes $\max_i |f(m, x_i)|$.

### Robust Estimation

To prevent outliers from dominating the objective, a robust loss function $\rho(r_i)$ should behave roughly quadratically near $r_i = 0$ (for inliers) and flatten out for large $|r_i|$ (so $\rho'(r_i) \approx 0$ for outliers). These loss functions are called **M-estimators** and include: Bisquare, Huber, Cauchy, and square.

#### Iteratively Reweighted Least Squares (IRLS)

The solution is found by set to zero the derivative of the objective function. To simplify computation is possible to associate a weight $w(r_i)$ to each $\rho(r_i)$ such that $\rho'(r_i) = r_i \cdot w(r_i)$:

$$\sum_i \frac{\partial}{\partial \theta_j} \rho(r_i) = \sum_i r_i \, w(r_i) \frac{\partial r_i}{\partial \theta_j} = 0$$

**Iterative Reweighted Least Squares (IRLS)** solves this equation iteratively:

1. Fix the weights $w(r_i^{(k-1)})$ using the residuals from the previous iteration.
2. Solve the weighted least-squares problem $\hat{\theta}^{(k)} = \arg\min_\theta \sum_i w(r_i^{(k-1)})\, r_i(\theta)^2$.

### Voting Approaches

To remove the influence of outliers, we can use **voting approaches**. Different models $m$ are selected and all the data points $x_i$ vote for the model that best fits them. The model with the most votes is selected as the best fit.

#### Hough Transform (HT)

In the **Hough Transform**, the models that the datum $x_i$ is compatible with are represented as $HT(x_i) = \{m \in \mathbb{R}^k : f(m, x_i) = 0\}$ and the votes for each model are given by $V_X(m) = \#\{x_i \in X : f(m, x_i) = 0\}$.

Hough transform has two representation:

- **Model space**: each point in the model space represents a line in the data space, that represents the set of data points compatible with the model.
- **Data space**: each point in the data space represents a curve in the model space ($X_i \cos \theta + Y_i \sin \theta - \rho = 0$) that represents the set of models compatible with the data point.

Given multiple data points, the curves in the model space intersect at the true model parameters.

In case of noisy data, the curves do not intersect at a single point, but they cluster around the true model parameters. The Hough transform can be implemented by discretizing the model space into cells and counting the number of curves that pass through each cell. The cell with the highest count corresponds to the best-fitting model.

This approach requires a complexity proportional to the number of cells in the model space, $O(M^K)$, where $M$ is the number of cells per dimension and $K$ is the number of model parameters.

#### Random Sample Consensus (RANSAC)

Unlike HT (where each point votes for all compatible models), RANSAC selects a random subset of the data points and fits a model to that subset.

The model is then evaluated against the entire dataset, and the number of inliers is counted (**Consensus Set**, $\{x_i \in X : |f(m, x_i)| < \epsilon\}$). The process is repeated multiple times, and the model with the highest number of inliers is selected as the best fit.

Then, the model is refined by fitting it to all the inliers in its consensus set.

To work properly, RANSAC needst to select a subset that contains only inliers. To have a probability $1 - \epsilon$ of selecting at least one all-inlier subset, we need repeat the process $n$ times, where $n$ is given by the formula:

$$(1 - r^s)^n < \epsilon$$

where $r$ is the estimated inlier fraction and $s$ is the size of the random sample.

## Digital Images

A digital RGB image is represented as a 3D numerical array $I \in \mathbb{R}^{R \times C \times 3}$, where $R$ and $C$ are spatial dimensions (rows and columns) and the third axis holds the color channels (red, green, blue). In practice, images are often stored in 8-bit unsigned integer format (`uint8`), where each channel is quantized to the range $[0, 255]$.

Videos extend this representation along a temporal axis $T$, forming $V \in \mathbb{R}^{R \times C \times 3 \times T}$. To avoid excessive storage requirements, images and videos are typically compressed using lossy or lossless codecs.

### Color Filters Array

Photosensors measure light intensity with no wavelength selectivity. To capture color information, a Color Filter Array (CFA) is used, which places wavelength-selective filters over the sensor grid so each pixel captures one color.

The Bayer pattern (RGGB) is a common CFA that samples green twice as often as red or blue.

**Demosaicing** is the process of reconstructing a full-color image from the raw CFA data.

![Bayer RGGB color filter array and demosaicing into three RGB planes](assets/bayer-pattern.drawio.svg)

Simple per-channel interpolation (such as bilinear averaging over neighbors) is fast, but there are several artifacts that can arise:

- **Zipper effect**: unnatural "on-off" intensity oscillations across pixels adjacent to edges.
- **False colors**: spurious hues caused by cross-channel inconsistency around sharp transitions or fine details.

## Image Transformations

Image transformations are operations that modify the pixel values of an image.

### Intensity Transformations

Intensity transformations are pixel-wise mappings that modify the intensity values of an image. They can be expressed as:

$$G(r, c) = T(I(r, c))$$

where:

- $G$ is the output image,
- $I$ is the input image,
- $T$ is the transformation function that operates independently on each pixel $(r, c)$.

#### Examples of intensity transformations

- **Gray-scale conversion**: RGB images can be converted to grayscale by applying a linear weighted sum of the color channels, reflecting human visual sensitivity to different wavelengths:
$$Gray(r, c) = 0.299 R(r, c) + 0.587 G(r, c) + 0.114 B(r, c)$$

- **Negative transformation**: Inverts the intensity values of an image, effectively producing a photographic negative:
$$G(r, c) = 255 - I(r, c)$$

- **Intensity rescaling**: Linearly stretches the intensity range to cover the full range $[0, 255]$:
$$G(r, c) = 255 \cdot \frac{I(r, c) - \min(I)}{\max(I) - \min(I)}$$

- **Gamma correction**: Applies a power-law transformation to stretch the intensity range at some range ($\gamma > 1$ stretches low intensities, $\gamma < 1$ stretches high intensities):
$$G(r, c) = I(r, c)^{\gamma}$$

- **Contrast stretching**: Enhances the contrast of an image by applying a piecewise linear transformation that boosts mid-range intensities while compressing extreme value:
$$G(r, c) = \frac{1 + m^e}{1 + (\frac{m}{I(r, c)})^e}$$

- **Thresholding**: Binarizes an image by mapping intensities above a threshold $\Gamma$ to $255$ and below to $0$:
$$G(r, c) = \begin{cases} 255 & \text{if } I(r, c) \ge \Gamma \\ 0 & \text{if } I(r, c) < \Gamma \end{cases}$$

- **Masking**: Similar to thresholding, but instead of producing a binary image, it retains the original intensity values for pixels above the threshold and sets others to zero:
$$G(r, c) = \begin{cases} I(r, c) & \text{if } I(r, c) \ge \Gamma \\ 0 & \text{if } I(r, c) < \Gamma \end{cases}$$

![Curves for negative, gamma correction, contrast stretching, thresholding, and masking](assets/intensity-transformations.drawio.svg)

### Histogram-Based Transformations

An **histogram** is a statistical representation of the distribution of pixel intensities in an image. It counts the number of pixels at each intensity level, providing insight into the overall brightness and contrast characteristics of the image.

For an image $I$ with intensity levels in the range $[0, L]$, the histogram $h_i$ for intensity level $i$ is defined as:

$$h_i = \#\{(r, c) : I(r, c) = i\}$$

#### Histogram Equalization

**Histogram equalization** is a technique that redistributes the intensity values to achieve a more uniform histogram. This is accomplished by mapping the original intensity levels to new levels based on the cumulative distribution function (CDF) of the histogram.

$$T(i) = \lfloor (L - 1) \sum_{j=0}^{i} p_j \rfloor$$

where:

- $p_j = h_j / N$ is the probability of intensity $j$,
- $L$ is the number of intensity levels (e.g., 256 for 8-bit images).

This technique will convert a compact histogram into a more spread-out one, but there will be gaps in the output histogram as it cannot create new distinct intensity levels.

#### Histogram Matching

**Histogram matching** is a technique that transforms the histogram of an input image $I_1$ to match a specified the one of a target image $I_2$. This is useful for applications such as exposure normalization, style transfer, and improving compositing consistency.

This is done by estimating a mapping $i' = T(i)$ such that the cumulative distribution function (CDF) $F$ of the source image $I_1$ aligns with the target CDF $G$ of $I_2$, i.e., $G(i') \approx F(i)$. This can be expressed as:

$$i' = G^{-1}(F(i))$$

### Linear Filters

**Linear filters** are a type of transformation that computes the output pixel value as a function of the input pixel values in a local neighborhood.

$$G(r, c) = T_U[I](r, c)$$

where:

- $I$ is the input image,
- $G$ is the output image,
- $U_{r,c}$ is the neighborhood around pixel $(r, c)$ ($\{I(r + u, c + v) : (u, v) \in U\}$),
- $T_U$ is the transformation applied to the neighborhood.

#### Correlation

**Correlation** is a linear operation that computes the dot product between a local neighborhood of the image and a kernel $w$ of the same size. It is defined as:

$$T[I](r, c) = (I \otimes w)(r, c) = \sum_{u=-L}^{L} \sum_{v=-L}^{L} w(u, v) \, I(r + u, c + v)$$

#### Normalized Cross-Correlation

Using raw correlation as a template matcher fails on bright regions because large pixel values can dominate the correlation result.

**Normalized (Zero) Cross-Correlation (NCC)** is a similarity measure that normalizes the correlation by the local mean and standard deviation of the patches. The NCC between two equal-sized patches $A$ and $B$ lies in $[-1, 1]$ and is invariant to mean intensity shifts:

$$\text{NCC}(A, B) = \frac{N(A, B)}{\sqrt{N(A, A)\, N(B, B)}}, \qquad N(A, B) = \sum_{u=-L}^{L} \sum_{v=-L}^{L} (A(u, v) - \bar{A})(B(u, v) - \bar{B})$$

##### Integral Image

**Integral image** $S$ is a technique that stores cumulative sums of pixel values to allow for rapid computation of local means and sums over rectangular regions. It is defined as:

$$S(x, y) = \sum_{r \le y,\, c \le x} I(r, c)$$

Any rectangular sum can be computed in constant time using as:

$$\sum_{y_1 \le r \le y_2,\, x_1 \le c \le x_2} I(r, c) = S(x_2, y_2) - S(x_2, y_1) - S(x_1, y_2) + S(x_1, y_1)$$

![Computing any rectangular sum in constant time using an integral image](assets/integral-image.drawio.svg)

### Convolution

**Convolution** is a linear operation similar to correlation, but it flips the kernel before computing the dot product. It is defined as:

$$(I \oplus w)(r, c) = \sum_{u=-L}^{L} \sum_{v=-L}^{L} w(u, v)\, I(r - u, c - v) = \sum_{u=-L}^{L} \sum_{v=-L}^{L} I(r + u, c + v)\, w(-u, -v)$$

To work with the edges of the image, padding is often applied to the input image, adding a border of zeros or replicating the edge pixels. This allows the convolution to be computed for all pixels in the original image, but can introduce artifacts at the borders.

![Comparison of correlation and convolution with a 180-degree flipped kernel](assets/convolution-vs-correlation.drawio.svg)

Convolution can be used for smoothing ($\frac{1}{9}$ or $\frac{1}{25}$) or normalization (Gaussian) filters:

$$H_{\sigma}(x, y) = \frac{1}{2\pi\sigma^2} \exp\!(-\frac{x^2 + y^2}{2\sigma^2})$$

**Properties:**

- **Linearity**: $((\lambda I_1 + \mu I_2)\otimes w) = \lambda(I_1\otimes w) + \mu(I_2\otimes w)$.
- **Associativity & distributivity**: $f\otimes(g\otimes w) = (f\otimes g)\otimes w$ and $f\otimes(g+w) = f\otimes g + f\otimes w$.
- **Commutativity**: $f\otimes g = g\otimes f$.
- **Shift invariance**: $(I(\cdot - r_0, \cdot - c_0)\otimes w)(r, c) = (I\otimes w)(r - r_0, c - c_0)$.

### Image Derivatives

A derivative is a linear operator that measures the rate of change of a function:

$$\frac{\partial f(x_n)}{\partial x} = \lim_{\epsilon \to 0} \frac{f(x_n + \epsilon) - f(x_n)}{\epsilon} \approx \frac{f(x_{n+1}) - f(x_n)}{\Delta x}$$

This is 1D approximation is equivalent to a convolution with the kernel $[1, -1]$ (or $[1, 0, -1]$ for a centered difference).

For 2D images, the partial derivatives along the $x$ and $y$ axes can be computed using convolution with the following kernels:

- **Prewitt**: $h_x = \begin{bmatrix} 1 & 0 & -1 \\ 1 & 0 & -1 \\ 1 & 0 & -1 \end{bmatrix}$, $h_y = \begin{bmatrix} 1 & 1 & 1 \\ 0 & 0 & 0 \\ -1 & -1 & -1 \end{bmatrix}$.

- **Sobel**: $h_x = \begin{bmatrix} 1 & 0 & -1 \\ 2 & 0 & -2 \\ 1 & 0 & -1 \end{bmatrix}$, $h_y = \begin{bmatrix} 1 & 2 & 1 \\ 0 & 0 & 0 \\ -1 & -2 & -1 \end{bmatrix}$.

The gradient vector $\nabla I(r, c) = [\nabla I_x(r, c), \nabla I_y(r, c)]^T$ points along the steepest intensity change (orthogonal to an edge contour), with magnitude and orientation:

$$|\nabla I| = \sqrt{(I \oplus d_x)^2 + (I \oplus d_y)^2}, \qquad \angle \nabla I(r, c) = \operatorname{atand} (\frac{\nabla I_y(r, c)}{\nabla I_x(r, c)})$$

#### Second-Order Derivatives

The discrete **Laplacian** sums second-order finite differences and is linear (convolutional):

$$\nabla^2 I = \frac{\partial^2 I}{\partial x^2} + \frac{\partial^2 I}{\partial y^2} \approx I(x+1, y) + I(x-1, y) + I(x, y-1) + I(x, y+1) - 4I(x, y)$$

The kernel for the Laplacian invariant to 90° rotations is:

$$h_{\nabla^2} = \begin{bmatrix} 0 & 1 & 0 \\ 1 & -4 & 1 \\ 0 & 1 & 0 \end{bmatrix}$$

For 45° rotations, the kernel is:
$$h_{\nabla^2} = \begin{bmatrix} 1 & 1 & 1 \\ 1 & -8 & 1 \\ 1 & 1 & 1 \end{bmatrix}$$

This highlights regions of rapid intensity change, which correspond to edges. By adding a scaled version of the Laplacian back to the original image, we can perform **image sharpening**:

$$G(r, c) = I(r, c) + k[\nabla^2 I(r, c)]$$

### Edge Detection

An **edge detector** is a filter that highlights regions of rapid intensity change, which correspond to edges in the image.

To be a good edge detector, it should satisfy three criteria:

- **Good detection**: minimize false positives and false negatives.
- **Good localization**: accurately locate the true edge positions.
- **Single response**: produce a single response at each edge location.

The magnitude of the gradient $|\nabla I|$ is a simple edge detector, but it is sensitive to noise and may produce multiple responses along an edge.

#### Canny Edge Detector

Designed for good detection, localization, and single-response edges, Canny's pipeline has three stages:

1. **Gaussian smoothing & gradients**: Perform noise reduction with a Gaussian filter, then compute the image gradients using a filter that is the derivative of a Gaussian. Than compute the gradient magnitude and quantized orientation, performing a threshold on the magnitude.

2. **Non-maximum suppression**: By reaching the local maxima of the gradient magnitude (the point with the highest value has the highest probability of being an edge). Once this point is found, is possible to search in the direction orthogonal to the gradient to find other points that are part of the edge. This allows to thin the edges and keep only the strongest responses.

3. **Hysteresis thresholding**: This is a way to find new starting points for edge or preserve connectivity. It's done by defining two thresholds `Low` and `High`:
    - If a pixel's gradient magnitude is above `High`, it's a `edge-pixel`.
    - If a pixel's gradient magnitude is below `Low`, it's discarded.
    - If a pixel's gradient magnitude is in the range `[Low, High]`, it's declared a `edge-pixel` only if it's directly connected to another `edge-pixel` or connected connected via pixels between `Low` and `High`.

![Canny edge detector pipeline with non-maximum suppression and hysteresis thresholding](assets/canny-pipeline.drawio.svg)

### Non-Linear Filters

**Non-linear filters** compute the output pixel value as a non-linear function of the input pixel values in a local neighborhood.

An example is the **median filter**, which replaces each pixel with the median of its neighborhood. This is particularly effective at removing impulsive noise (salt-and-pepper noise) while preserving edges better than linear smoothing filters.

### Morphological Operations

Morphological operations are fundamental tools in image processing that operate on the shape of objects in an image.

They are typically applied to binary images $I \in \{0, 1\}^{R \times C}$ that support Boolean operations (NOT, union, intersection, XOR).

The basic morphological operations are defined using a binary mask $U$ that defines the neighborhood for the operation. The most common operations are:

- **Erosion**: replaces each pixel with the neighbourhood minimum that shrinks boundaries and removes small objects.
- **Dilation**: replaces each pixel with the neighbourhood maximum that expands boundaries and fills small holes.
- **Opening**: erosion followed by dilation; smooths contours and removes small foreground connections.
- **Closing**: dilation followed by erosion; bridges narrow breaks and fills small holes.

![Erosion, dilation, opening, and closing with a 3x3 cross structuring element](assets/morphological-operations.drawio.svg)

## Feature Detection and Matching

**Geometric matching** is the process of finding corresponding 2D points across two images that are projections of the same 3D scene point. This is done by finding **features** in each image and matching them based on their appearance. The features are typically **keypoints** (distinctive points) and **descriptors** (vectors that summarize the local appearance around each keypoint).

Features are extracted independently from each image. The standard pipeline is:

1. **Keypoint detection**: Find distinctive points in each image that are invariant to geometric and photometric transformations (e.g., corners, blobs, edges).
2. **Region definition & normalization**: define a local region around each keypoint, balancing discriminability and robustness. Than normalize the region.
3. **Descriptor computation**: summarize the normalized region into a vector that describes that region.
4. **Descriptor matching**: compare the descriptors of the two images to find corresponding points. Using a distance metric and a threshold to determine matches.

### Keypoint Detection

A good keypoint is:

- **Distinctive**: it has a discriminative neighbor that allows it to be stands out from its surroundings and be matched across images.
- **Stable**: it is robust to geometric and photometric transformations, such as translation, rotation, scale, illumination changes, and noise.

The dissimilarity between a patch at $(r, c)$ and a shifted patch at $(r+x, c+y)$ is measured by the **Sum of Squared Differences (SSD)**:

$$E_{x,y}(r, c) = \sum_{(u,v)\in U_{r,c}} w_{r,c}(u, v)\,[I(u, v) - I(u+x, v+y)]^2$$

- **Flat region**: small $E_{x,y}$ in all directions.
- **Edge**: small $E_{x,y}$ along the edge, large across it.
- **Corner**: large $E_{x,y}$ in all directions.

#### Moravec Corner Detector

Moravec evaluates SSD over fixed discrete displacements $t = (x, y) \in \{(1,0), (0,1), (-1,0), (0,-1)\}$, and takes the minimum response $E_{min}(r, c) = \min_t E_t(r, c)$. That value is compared to a threshold $\Gamma$ to determine whether $(r, c)$ is a corner.

Noisy responses are mitigated by Gaussian window weights $w_{r,c}$.

This is **asinotropic** because it only considers a few discrete directions, and a rotation might lead into different responses.

#### Harris-Stephens Corner Detector

To handle arbitrary displacements $(x, y)$, expand $I(u+x, v+y)$ via first-order Taylor series:

$$E_{x,y}(r, c) \approx [x, y]\, M_{r,c} \begin{bmatrix} x \\ y \end{bmatrix}, \qquad M_{r,c} = \begin{bmatrix} (I_x^2 \oplus w)(r, c) & (I_x I_y \oplus w)(r, c) \\ (I_x I_y \oplus w)(r, c) & (I_y^2 \oplus w)(r, c) \end{bmatrix}$$

where:

- $I_x, I_y$ are the image derivatives that can be precomputed,
- $w$ is a Gaussian window that weights the SSD in the local neighborhood.

A corner is a location where the minimum eigenvalue of $M_{r,c}$ is large ($SVD(M_{r,c})$). To avoid computing the SVD, Harris takes the local maxima of:

$$CIM = \det(M) - k\,\operatorname{Tr}(M) = (I_x^2 I_y^2 - (I_x I_y)^2) - k(I_x^2 + I_y^2)$$

where:

- $k$ is a constant that balances the sensitivity to edges versus corners,
- $J_x^2 = I_x^2 \oplus w$,
- $J_y^2 = I_y^2 \oplus w$,
- $J_{xy} = I_x I_y \oplus w$.

This is **isotropic** because it considers all directions, but its not to similarities, affinities and intensity scaling.

#### FAST

**Features from Accellerated Segment Test (FAST)** inspects a circle of 16 pixels around candidate $I(r, c)$ and checks whether 12 contiguous pixels are brighter or darker than $I(r, c)$ by a threshold.

A rapid rejection test checks pixels in the four cardinal directions and if at least 3 of them satisfy the condition, the algorithm proceeds to check the remaining pixels.

#### SIFT Detector

**Scale Invariant Feature Transform (SIFT)** detects keypoints that are invariant to translation, rotation, scale, and illumination changes:

1. **Gaussian pyramid**: convolve $I$ with Gaussian kernels $G_\sigma$ to form $L(x, y, \sigma) = (G_\sigma \odot I)(x, y)$, and downsample each octave.

2. **Difference-of-Gaussians (DoG)**: acts as a blob detector that approximates the scale-normalized Laplacian of Gaussian by subtracting adjacent blurred layers within each octave:
  $$D(x, y, \sigma) = L(x, y, k\sigma) - L(x, y, \sigma) = ((G_{k\sigma} - G_\sigma) \odot I)(x, y)$$

3. **Keypoint localization**: keypoints are found by searching for local extrema in the DoG scale space. Each point is compared to its 26 neighbors: 8 spatial neighbors in the same scale, 9 neighbors in the scale above, and 9 neighbors in the scale below. A point is considered a keypoint if it is either a maximum or minimum compared to all of these neighbors.

4. **Refinement**: fit a 3D quadratic function in $(r, c, \sigma)$ and associate the extrema with the 3D-fitted location $(\hat{r}, \hat{c}, \hat{\sigma})$.

5. **Low-contrast & edge removal**: discard extrema with low $|D(\hat{r}, \hat{c}, \hat{\sigma})|$ and suppress edge responses where the 2D Hessian $H = \begin{bmatrix} D_{xx} & D_{xy} \\ D_{xy} & D_{yy} \end{bmatrix}$ does not have two large eigenvalues.

6. **Scale assignment**: assign a scale $\hat{\sigma}$ to each keypoint by finding the scale at which the DoG response is maximal.

7. **Orientation assignment**: in a $16 \times 16$ neighbourhood of $(r, c)$, compute the gradient magnitude $m(r, c)$ and orientation $\theta(r, c)$, then build a 36-bin ($10^\circ$/bin) gradient orientation histogram weighted by gradient magnitude and a Gaussian weight to give more weight to the center. The highest peak sets the principal orientation $\hat{\theta}$ (and any peak within 80% creates an additional keypoint), refined by fitting a parabola to the 3 closest bins.

##### SIFT Descriptor

Descriptors are computed relative to each keypoint's assigned $(\hat{x}, \hat{y}, \hat{\sigma}, \hat{\theta})$. The $16 \times 16$ region is divided into a $4 \times 4$ grid of subregions, each holding an 8-bin gradient orientation histogram weighted by magnitude and distance from the center.

This is invariant to linear illumination changes because gradients ignore additive shifts, but nonlinear illumination changes can still affect the descriptor. To mitigate this, the descriptor vector $v$ is normalized to unit length and its components are clipped at `0.2` before re-normalization.

#### Histogram of Oriented Gradients (HOG)

**Histogram of Oriented Gradients (HOG)** divides the image into a dense grid of cells, computes a histogram of gradient orientations for each cell.

To make the descriptor robust to illumination changes, HOG groups cells into blocks and normalizes the cell histograms within each block.

### Feature Matching

**Feature matching** is the process of finding correspondences between two sets of descriptors $X_1 \in \mathbb{R}^{N_1 \times d}$ and $X_2 \in \mathbb{R}^{N_2 \times d}$. The similarity between descriptors is typically measured using the Euclidean distance:

$$\mathbf{x}_i^j = \arg\min_{\mathbf{x}_j \in X_1} |\mathbf{x}_i - \mathbf{x}_j|_2$$

The search can be performed:

- **Linear search**: taking a descriptor from $X_2$ and computing its distance to all descriptors in $X_1$ ($O(N_1)$).
- **K-d trees**: a data structure that partitions the descriptor space into a binary tree, allowing for faster nearest-neighbor searches ($O(\log N_1)$).

#### Lowe's Ratio Test

To separate a good match from a bad one, Lowe proposed the **ratio test**. It takes the ratio of the distance to the closest match and the distance to the second-closest match. If this ratio is below a threshold $T$, the match is considered good; otherwise, it is discarded:

$$\frac{|\mathbf{x}_i - \mathbf{x}_i^k|_2}{|\mathbf{x}_i - \mathbf{x}_i^j|_2} > T$$

#### Geometric Verification

The **geometric verification** step checks whether the matched keypoints are consistent with a geometric transformation (e.g., homography, fundamental matrix) between the two images.
