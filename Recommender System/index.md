---
title: "Recommender System"
author:
  - "Andrea Lunghi"
---


A **recommender system** suggests items that should be useful to a user, either by tailoring suggestions to individual behavior (**personalized**) or by relying on aggregate user behavior and editorial choices (**non-personalized**).

Rather than acting as a static lookup table, the system forms a feedback loop: a dataset of users, items, and interactions feeds an algorithm that builds a model, which serves recommendations through a user interface and captures new user feedback.

```mermaid
graph LR
    A[Dataset] --> B[Algorithm]
    B --> C[Model]
    C --> D[User Interface]
    D --> E[User Interaction]
    E --> A
```

## Data Structures for Recommendation

### Item Content Matrix (ICM)

The **Item Content Matrix (ICM)** stores item metadata as a matrix with items $i$ as rows and attributes $a$ as columns.

Each entry indicates how strongly an attribute applies to an item:

- **Boolean / binary:** presence or absence of an attribute (e.g., whether an actor appears in a movie, with `0` the item not having the attribute).

- **Float:** continuous weight or degree of attribute presence (e.g., `0.5`).

### User-Rating Matrix (URM)

The **User-Rating Matrix (URM)** $R$ records interactions between users $u$ (rows) and items $i$ (columns), where cell $r_{ui}$ represents the feedback from user $u$ on item $i$.

Usually URMs are heavily **sparse**, as each user interacts with only a tiny fraction of the catalog, most entries are missing, and the matrix is mostly zeros.

#### Explicit vs Implicit Feedback

It's possible to collect user feedback in two ways:

- **Explicit feedback:** The user directly provides a rating or review (e.g., $r_{ui} \in \{1, 2, 3, 4, 5\}$). Smaller scales require less effort and yield more ratings, whereas larger scales increase effort and produce fewer ratings.
- **Implicit feedback:** The rating is inferred from user activity (e.g., movie watch time, song streams, purchases, cart additions, or article read duration), often modeled as $r_{ui} \in \{0, 1\}$. Implicit data is easier to collect than explicit ratings, but its meaning is noisier and context-dependent.

## Non-Personalized Recommendation

**Non-personalized recommenders** produce the same ranked item list for every user. They can be editorially curated or computed algorithmically, and they are the only option when no user history exists.

### Top Popular

**Top Popular** ranks items by how many interactions or ratings they have accumulated across all users, ignoring rating values:

$$b_i = \sum_{u \in U} \mathbb{1}_{r_{ui} > 0}$$

where:

- $b_i$ is the popularity score (number of non-zero interactions) of item $i$
- $U$ is the set of all users
- $r_{ui}$ is the interaction/rating of user $u$ on item $i$

Top Popular often leads to obvious/trivial recommendations and can surface items that accumulated many *negative* interactions.

### Best Rated

**Best Rated** ranks items by their average non-zero rating rather than raw interaction count:

$$b_i = \frac{\sum_{u \in U} r_{ui}}{N_i + t}$$

where:

- $r_{ui}$ is the non-zero rating given by user $u$ to item $i$
- $N_i = \sum_{u \in U} \mathbb{1}_{r_{ui} > 0}$ is the number of users who rated item $i$
- $t \ge 0$ is a constant **shrink term** (support)

The shrink term $t$ prevents items with few ratings from achieving artificially high averages. For example, a single 5-star review would give an item a $5.0$ average if $t = 0$, making it easy to game the metric. By adding $t > 0$, low-sample averages are pulled down toward zero, penalizing items with few ratings.

### Global Effect

**Global Effect** decomposes explicit ratings into overall rating tendency, item quality offset, and user generosity offset to produce a more robust ranking:

1. **Global bias**: The mean of all $N$ non-zero explicit ratings:
$$\mu = \frac{\sum_{u \in U,\, i \in I} r_{ui}}{N}$$

2. **Ratings after global bias**: Remove the global bias from each non-zero rating to isolate item and user effects:
$$r_{ui}' = r_{ui} - \mu$$

3. **Item bias**: The average rating for item $i$ across its $N_i$ non-zero ratings:
$$b_i = \frac{\sum_{u \in U} r_{ui}'}{N_i + t}$$

4. **Ratings after item bias**: Remove the item bias from each rating to isolate user effects:
$$r_{ui}'' = r_{ui}' - b_i$$

5. **User bias**: The average rating for user $u$ across their $N_u$ non-zero ratings:
$$b_u = \frac{\sum_{i \in I} r_{ui}''}{N_u + t}$$

6. **Predicted rating:**
$$\tilde{r}_{ui} = \mu + b_i + b_u$$
