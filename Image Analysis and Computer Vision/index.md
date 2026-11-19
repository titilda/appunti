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

### Pin-hole camera model

A point $P$ at finite distance $Z$ emits rays that are not parallel. They converge at a distance $r$ behind the lens given by the Fresnel Law:

$$\frac{1}{Z} + \frac{1}{r} = \frac{1}{f}$$

As each distance $Z$ corresponds to a different $r$, the lens can only focus on one depth at a time.

If the distance $Z(P)$ is much larger than the lens aperture $a$ ($Z(P) \gg a$), the rays from $P$ are effectively parallel and the ray will hit the image plane at a fixed position $f$.

This model is called **pin-hole camera** and represent the lens as a single point (the **center of projection** O).

With this all the rays from $P = (X, Y, Z)$ pass through O and hit the image plane at a single point $p = (x, y)$ at position:

$$x = f\,\frac{X}{Z}, \qquad y = f\,\frac{Y}{Z}$$
