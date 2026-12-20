---
title: "Recommender System"
author:
  - "Andrea Lunghi"
---


## Data Structures for Recommendation

### Item Content Matrix (ICM)

The **Item Content Matrix (ICM)** ($C \in \mathbb{R}^{|I| \times |A|}$) stores item metadata as a matrix with items $i$ as rows and attributes $a$ as columns.

Each entry indicates how strongly an attribute applies to an item:

- **Boolean / binary:** presence or absence of an attribute (e.g., whether an actor appears in a movie, with `0` the item not having the attribute).

- **Float:** continuous weight or degree of attribute presence (e.g., `0.5`).

### User-Rating Matrix (URM)

The **User-Rating Matrix (URM)** ($R \in \mathbb{R}^{|U| \times |I|}$) records interactions between users $u$ (rows) and items $i$ (columns), where cell $r_{ui}$ represents the feedback from user $u$ on item $i$.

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

## Recommender System Evaluation

Recommender systems form a feedback loop: a *dataset* of users, items, and interactions feeds an *algorithm* that builds a *model*, which serves recommendations through a *user interface*, and captures new user feedback.

```mermaid
graph LR
    A[Dataset] --> B[Algorithm]
    B --> C[Model]
    C --> D[User Interface]
    D --> E[User Interaction]
    E --> A
```

The quality is evaluated:

- **Offline**: Using historical datasets, algorithms, and partitioning/metrics to measure generalization and performance.
- **Online**: Capturing real user interaction and UI effects to assess the system's impact in a live environment.

### Quality Indicators

#### User-Centric Metrics

The main metric is **Accuracy / Relevance** that measures how well recommended items match what a user likes—based on predicted rating values. It reflects short-term alignment and favors safe choices (*exploitation*).

Then there are **Beyond-accuracy** metrics that represent more riskier recommendations to that might increase user satisfaction and long-term engagement (*exploration*):

- **Diversity**: Whether recommendations vary or repeat minor variations of the same thing. Low diversity feels becomes boring or trivial, higher diversity supports discovery.
- **Novelty**: Whether recommended items are unfamiliar to the user. Popular items are often already known or consumed outside the platform.
- **Serendipity**: Whether recommendations surprise the user with unexpected items—outside usual searches and hard to discover alone, but that are also relevant.
- **Coverage**: The fraction of catalogue items recommended at least once. Optimizing solely for relevance concentrates recommendations on a narrow, safe subset.
- **Consistency**: How quickly recommendations change over time. Immediate change based on latest interaction means rapid adaptation but might disorient the user.
- **Fairness**: Whether recommendation quality is consistent across user groups and whether content providers receive equitable exposure rather than systemic bias.

#### Ops-Centric Metrics

**Ops-Centric Metrics** measure the system's operational performance:

- **Scalability**: How expensive is to train the model in terms of energy and memory, and how frequently retrain is to avoid staleness.
  - **inductive** models can incorporate new data/users without full retraining (typically via $\tilde{r}_u = g(\text{model}, r_u)$).
  - **transductive** models rely on memorized training quantities and cannot handle new users without updating/retraining (typically $\tilde{r}_u = g(\text{model}, u)$).
- **Serving time**: Latency to produce recommendations. This comprehend the generation and the postprocessing (filtering or business logic) of the recommendation list.

### Online Evaluation

Online evaluation measures real user reactions and interaction with the system in a live environment. It is the most reliable evaluation method, but it is expensive and slow to run.

- **Direct user feedback**: Request explicit ratings from users (5 star, like, etc). This can annoy the users and suffer from low reliability if intrusive, so it works best when optional.
- **A/B testing**: Routes part of live traffic across variants and compares outcomes before full rollout. In case of negative performance, the impact is isolated.
- **Controlled experiments**: Participants test a feature in a non-production or controlled setup. This leads to a non natural context that might affect the actions.
- **Crowdsourcing**: Pays online participants to perform tasks, not in a controlled environment.

### Offline Evaluation

Offline evaluation tests the generalization on historical interaction data. It is cheaper and faster than online evaluation.

#### Rating Prediction

**Rating prediction** evaluate how closely predicted ratings $\tilde{r}_{ui}$ match ground-truth ratings $r_{ui}$ on a test set $T$ of size $N_T$.

The error can be measured with **Mean Absolute Error (MAE)** or **Mean Squared Error (MSE)**:

$$\text{MAE} = \frac{\sum_{(u,i) \in T} |r_{ui} - \tilde{r}_{ui}|}{N_T}$$

$$\text{MSE} = \frac{\sum_{(u,i) \in T} (r_{ui} - \tilde{r}_{ui})^2}{N_T}$$

Error metrics assume **Missing at Random (MAR)** where unknown entries have the same distribution as the observed entries. This is false in practice because most unrated items are items users chose not to interact with and dislike.

#### Classification Metrics

**Classification metrics** evaluate how well the system predicts whether an item is relevant or not to a user.

- **True Positives (TP)**: Recommended items that are relevant.
- **False Positives (FP)**: Recommended items that are non-relevant.
- **False Negatives (FN)**: Relevant test items not recommended.
- **True Negatives (TN)**: Non-relevant items not recommended.

From these, we can compute **Recall** and **Precision**:

$$\text{Recall}(N) = \frac{\text{TP}}{\text{TP} + \text{FN}} = \frac{\#\text{hits}}{\#\text{relevant test items}}$$

$$\text{Precision}(N) = \frac{\text{TP}}{\text{TP} + \text{FP}} = \frac{\#\text{hits}}{N}$$

Classification metrics treat unknown ratings under the **Missing as Negative (MAN)** assumption where unknown items are treated as non-relevant. This is more realistic than MAR, but still an approximation.

#### Ranking Metric

**Ranking metrics** evaluate how well the system orders items by relevance.

In this case a list of $N$ recommended items is produced for each user, and the order matters. As $N$ increases, it is possible to define different behaviors for different recommenders:

- **Perfect recommender**: Maintains precision of $1$ while recall rises to $1$ as all relevant items are retrieved, then precision drops as non-relevant items fill the list.
- **Random recommender**: Recall increases with $N$ while precision stays roughly constant around the relevant-item base rate (with high empirical variance).
- **Anti-perfect recommender**: Places relevant items at the very end, keeping precision near $0$ until non-relevant items are exhausted.
- **Normal recommender**: Typically trades off decreasing precision for increasing recall as $N$ increases.

The area under the precision-recall curve define the **Average Precision (AP)**, that usually is truncated at a cutoff $N$ as $\text{AP}(N)$, and the **Mean Average Precision (MAP)** averages AP across users.

**Discounted Cumulative Gain (DCG)** rewards relevant items while discounting lower ranks:

$$\text{DCG}@N = \sum_{i=1}^{N} \frac{\text{rel}(i)}{\log_2(i + 1)}$$

where $\text{rel}(i) \in \{0, 1\}$ indicates relevance at rank $i$.

This value can be normalized by the ideal ranking $\text{IDCG}@N$ (all relevant items placed at the top up to $N$) to obtain the **Normalized Discounted Cumulative Gain (NDCG)**:

$$\text{NDCG}@N = \frac{\text{DCG}@N}{\text{IDCG}@N}$$

#### Dataset Partitioning

Datasets are split into training and test sets to evaluate generalization. The split can be done in several ways:

- **Hold-out of ratings**: Hides a subset of ratings for testing while leaving other ratings of the same users in training.
- **Hold-out of users**: Hides entire test users' interactions from training so test users are unseen during model training; only applicable to **inductive** models.
- **Time-based split**: Splits interactions by timestamp so training precedes testing, preventing leakage from the future. Choosing the cutoff involves trade-offs: a short test window assumes frequent retraining, a long window risks model staleness.

## Content-Based Filtering

Content-based filtering (CBF) compares items using their attributes. The underlying assumption is that a user who likes an item will likely enjoy items with similar attributes.

### Similarity

The similarity between items $i$ and $j$ can be computed using their attribute vectors $\vec{i}$ and $\vec{j}$ (rows of the ICM $C$).

The simplest approach is a raw dot product, which counts shared attributes but is unbounded and favors items with many attributes:

$$s_{ij} = \vec{i} \cdot \vec{j} = \sum_a i_a j_a$$

Normalizing it leads to the **cosine similarity**, which measures the cosine of the angle $\theta$ between vectors, preventing items with many attributes from dominating:

$$s_{ij} = \frac{\sum_a i_a j_a}{\sqrt{\sum_a i_a^2 \cdot \sum_a j_a^2}} = \frac{\vec{i} \cdot \vec{j}}{|\vec{i}|_2 \cdot |\vec{j}|_2} = \cos\theta$$

To penalize high similarities between items with low attributes, a **shrink term** $t$ is added to the denominator:

$$s_{ij} = \frac{\vec{i} \cdot \vec{j}}{|\vec{i}|_2 \cdot |\vec{j}|_2 + t}$$

It is possible to represent all the pairwise similarities between items in a single matrix $S \in \mathbb{R}^{|I| \times |I|}$, where each entry $s_{ij}$ is the similarity between items $i$ and $j$. Most similarity matrices are **symmetric** ($s_{ij} = s_{ji}$) and the main diagonal is usually removed to avoid recommending itself.

$$S = \frac{C \cdot C^T}{\vec{n} \otimes \vec{n} + t}$$

where:

- $C \in \mathbb{R}^{|I| \times |A|}$ is the item-content matrix (ICM)
- $\vec{n} \in \mathbb{R}^{|I|}$ is the vector of item norms ($n_i = \sqrt{\sum_{a \in A} c_{ia}^2}$)
- $t$ is the shrink term.

### Content-Based Recommendation

Content-based recommendation uses the similarity matrix $S$ to find items similar to those the user has interacted with:

$$\tilde{r}_{ui} = \frac{\sum_j r_{uj} \cdot s_{ji}}{\sum_j s_{ji}}$$

For **top-$N$ recommendation**, ranking order is preserved without the normalization.

### K-Nearest Neighbors (KNN)

A full similarity matrix is dense (computationally heavy) and contains many small similarity values that act as noise. Keeping only the $K$ highest similarities per item row sparsifies $S$ and filters out weak/noisy neighbors:

$$\tilde{r}_{ui} = \frac{\sum_{j \in \text{KNN}(i)} r_{uj} \cdot s_{ji}}{\sum_{j \in \text{KNN}(i)} s_{ji}}$$

A very small $K$ leaves too little data for reliable estimation, while a very large $K$ reintroduces noisy low-similarity items.

### TF-IDF

To increase the discriminative power of item attributes, it is possible to assign weights to each attribute rather than treating them equally. This is especially useful when some attributes are more informative than others.

The first step is to compute the **Term Frequency (TF)** of each attribute for each item, which measures how often an attribute appears in an item relative to the total number of attributes for that item (for binary attributes, this is often $1$). Items with many attributes will have smaller weights for each individual attribute:

$$\text{TF}_{a,i} = \frac{N_{a,i}}{N_i}$$

The second step is to compute the **Inverse Document Frequency (IDF)** of each attribute, which measures how specific an attribute is across the entire catalogue of $N_{\text{ITEMS}}$ items. An item attribute that appears in all items carries no discriminative signal, while rarer attributes receive higher weight:

$$\text{IDF}_a = \log \frac{N_{\text{ITEMS}}}{N_a}$$

Toghether, they form the **TF-IDF** weighting:

$$\text{TF-IDF} = \text{TF} \times \text{IDF}$$

## Collaborative Filtering

**Collaborative filtering** (CF) drops item attributes and relies purely on past user-item interactions in the *User-Rating Matrix* $R$. It uses the assumption that users who liked similar items in the past will like similar items in the future.

### User-Based KNN

The similarity between users $u$ and $v$ can be computed using their rating vectors $\vec{r}_u$ and $\vec{r}_v$ (rows of the URM $R$):

- For **implicit ratings**, the similarity is computed using **cosine similarity** with a shrink term $t$:
$$s_{uv} = \frac{\sum_i r_{ui} \cdot r_{vi}}{\|\vec{r}_u\| \cdot \|\vec{r}_v\| + t}$$

- For **explicit ratings**, users have different rating scales and tendencies (e.g., generous vs. harsh raters). Change the raw ratings to consider each user's average rating gives the **Pearson correlation coefficient**:
$$s_{uv} = \frac{\sum_i (r_{ui} - \bar{r}_u) \cdot (r_{vi} - \bar{r}_v)}{\sqrt{\sum_i (r_{ui} - \bar{r}_u)^2 \cdot \sum_i (r_{vi} - \bar{r}_v)^2} + t}$$

Then is possible to introduce sparsity by keeping only the $K$ nearest neighbors $\text{KNN}(u)$ for each user $u$:

$$\tilde{r}_{ui} = \frac{\sum_{v \in \text{KNN}(u)} r_{vi} \cdot s_{vu}}{\sum_{v \in \text{KNN}(u)} s_{vu}}$$

For the explicit rating the mean of the user is added back to the prediction:

$$\tilde{r}_{ui} = \bar{r}_u + \frac{\sum_{v \in \text{KNN}(u)} (r_{vi} - \bar{r}_v) \cdot s_{vu}}{\sum_{v \in \text{KNN}(u)} s_{vu}}$$

This method is **transductive** with respect to new users, as a new user $u'$ is absent from the user-user similarity matrix and requires updating the model to compute $\tilde{r}_{u'i}$.

### Item-Based KNN

The similarity between items $i$ and $j$ can be computed using their rating vectors $\vec{r}_i$ and $\vec{r}_j$ (columns of the URM $R$):

- For **implicit ratings**, the similarity is computed using **cosine similarity** with a shrink term $t$:

$$s_{ij} = \frac{\sum_u r_{ui} \cdot r_{uj}}{\|\vec{r}_i\|_2 \cdot \|\vec{r}_j\|_2 + t}$$

- For **explicit ratings**, it uses **adjusted cosine similarity**, that subtracts each user's average rating $\bar{r}_u$ (with shrink term $t$) to remove rating-scale differences across users:

$$s_{ij} = \frac{\sum_u (r_{ui} - \bar{r}_u) \cdot (r_{uj} - \bar{r}_u)}{\sqrt{\sum_u (r_{ui} - \bar{r}_u)^2 \cdot \sum_u (r_{uj} - \bar{r}_u)^2} + t}$$

This method is **inductive** with respect to new users, as it can predict $\tilde{r}_{u'i}$ for a new user $u'$ using their profile $r_{u'}$ and the existing item-item similarity matrix.

## SLIM

**Sparse Linear Method (SLIM)** is a item-based collaborative algorithm that learns a sparse item-item similarity matrix $S \in \mathbb{R}^{|I| \times |I|}$, that is used to predict ratings as $\tilde{R} = RS$ ($\tilde{r}_{ui} = \sum_j r_{uj} s_{ji}$).

The value of $s_{ji}$ is learned from the training data to minimize the error function $E(S)$ between predicted and observed ratings:

$$S^* = \argmin_S E(S)$$

The error function is typically the **Mean Squared Error (MSE)** on observed interactions $R^+$:

$$E(S) = |R - RS|_{R^+}^2$$

Without constraints, the trivial solution $S^* = I$ makes $RS = R$ with zero error, which overfits and is useless for recommendation. SLIM enforces $\text{diag}(S) = 0$ to prevent the identity solution.

Then are added the regularization constraints to avoid overfitting and produce a sparse similarity matrix:

- **L2 (Ridge) regularization**: Penalizes squared weights $\lambda_2 |S|_F^2 = \lambda_2 \sum_{ij} s_{ij}^2$.
- **L1 (Lasso) regularization**: Penalizes absolute weights $\lambda_1 |S|_1 = \lambda_1 \sum_{ij} |s_{ij}|$.

$$E(S) = |R - RS|_{R^+}^2 + \lambda_2 |S|_F^2 + \lambda_1 |S|_1$$

The value of $S$ is learned by minimizing $E(S)$ with respect to each column $s_{*i}$ (the similarity of item $i$ to all other items) independently. This is done with gradient descent, which iteratively updates $s_{*i}$ in the direction of the negative gradient of $E(S)$ until convergence.

$$\frac{\partial E(S)}{\partial s_{*i}} = -2(r_{ui} - r_u s_{*i}) r_u^T + 2\lambda_2 s_{*i} + \lambda_1 \operatorname{sign}(s_{*i})$$

$$s_{*i} \leftarrow s_{*i} - l \frac{\partial E(S)}{\partial s_{*i}}$$

where:

- $l$ is the learning rate

## Matrix Factorization

**Matrix Factorization (MF)** is a latent factor method for collaborative filtering where each user $u$ and item $i$ is represented by a low-dimensional vector of $K$ latent features (embeddings). Unlike explicit content attributes, latent factors are learned from interaction data and have no interpretability.

A low amount of latent factors $K$ reduce personalization and bias toward popular items, while a high $K$ risks overfitting and poor scalability on large datasets.

The user $u$ embeddings $\vec{x}_u$ represent the user's preferences, while the item $i$ embeddings $\vec{y}_{*i}$ represent the item's characteristics. The predicted rating $\tilde{r}_{ui}$ is computed as the dot product of their latent vectors:

$$\tilde{r}_{ui} = \sum_k x_{uk} \cdot y_{ki} = \vec{x}_u \cdot \vec{y}_{*i}$$

In matrix form, $X \in \mathbb{R}^{|U| \times K}$ contains all user embeddings and $Y \in \mathbb{R}^{K \times |I|}$ contains all item embeddings, so the predicted rating matrix is $\tilde{R} = X \cdot Y$.

### MF-MSE

**MF-MSE** is a basic matrix factorization model that minimizes the mean squared error with L2 normalization between predicted and observed ratings:

$$E(X, Y) = |R - XY|_{R^+}^2 + \lambda_x |X|_F^2 + \lambda_y |Y|_F^2$$

Then the optimazation is performed with gradient descent on the user and item embeddings $X$ and $Y$:

$$\frac{\partial E(X, Y)}{\partial x_u} = -2(r_{ui} - x_u y_{i*}) y_{i*}^T + 2\lambda_x x_u \quad\frac{\partial E(X, Y)}{\partial y_{i*}} = -2(r_{ui} - x_u y_{i*}) x_u^T + 2\lambda_y y_{i*}$$

$$x_u \leftarrow x_u - l \frac{\partial E(X, Y)}{\partial x_u}, \qquad y_{i*} \leftarrow y_{i*} - l \frac{\partial E(X, Y)}{\partial y_{i*}}$$

MF_MSE uses the *Missing at Random (MAR)* assumption.

### BiasedMF

**BiasedMF** adds learned global $\mu \in \mathbb{R}$, user $b_u \in \mathbb{R}^{|U|}$, and item bias terms $b_i \in \mathbb{R}^{|I|}$ to the predicted rating:

$$\tilde{r}_{ui} = \mu + b_u + b_i + \sum_k x_{uk} \cdot y_{ki}$$

### Implicit Alternating Least Squares (iALS)

**Implicit Alternating Least Squares (iALS)** is a matrix factorization model that uses the *missing as negative (MAN)* assumption to handle implicit feedback datasets. As $R$ is mostly sparse, iALS introduce a confidence weight $c_{ui}$ to penalize missing interactions less than observed ones:

$$c_{ui} = 1 + \alpha r_{ui}$$

where:

- $\alpha$ is a hyperparameter that controls the penalty strength.

The interaction is modeled as a binary preference $p_{ui}$:
$$p_{ui} = \begin{cases} 1 & \text{if } r_{ui} > 0 \\ 0 & \text{if } r_{ui} = 0 \end{cases}$$

The objective is to minimize:

$$X^*, Y^* = \argmin_{X, Y} \sum_{u, i \in R} c_{ui}(p_{ui} - \tilde{p}_{ui})^2 + \lambda_x |X|_F^2 + \lambda_y |Y|_F^2$$

The **Alternating Least Squares (ALS)** initializes $X$ and $Y$ randomly and alternates between fixing $X$ to solve for $Y$ analytically and fixing $Y$ to solve for $X$ analytically until convergence (without L1 regularization).

The update rule for user $u$ is derived by setting the gradient of the objective function with respect to $x_u$ to zero:

$$x_u = (Y C_u Y^T + \lambda_x I)^{-1} Y C_u p_u$$

Computing $Y C_u Y^T$ can be decomposed into a precomputable term $Y Y^T$ and a sparse term $Y(C_u - I)Y^T$:

$$Y C_u Y^T = Y Y^T + Y(C_u - I)Y^T$$

### AsymmetricSVD

Standard MF models like BiasedMF and iALS are **transductive** for new users and items. **AsymmetricSVD** is an **inductive** matrix factorization model that defines user embeddings as a function of their interaction profile $X = R \cdot Z$ ($Z \in \mathbb{R}^{|I| \times K}$), allowing predictions for new users without retraining.

The prediction is computed as:

$$\tilde{R} = R \cdot Z \cdot Y = R \cdot S$$

where $S = ZY$ is generally non-symmetric, hence the name *"asymmetric"*.
