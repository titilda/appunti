---
title: "Streaming Data Analytics"
author:
- "Andrea Lunghi"
---

## Streaming Architectures

Instead of collecting data in a repository to analyze it later, it's possible to process data in real-time as it flows through the system, returning results on time.

### Publish-Subscribe Systems

An **event-based system** decouples producers and consumers by using events as the primary means of communication. In a publish-subscribe model, producers write events to an **event store** or broker once, and consumers read them asynchronously.

- **Content-based systems:** Subscribers declare filters over message attributes, and routing depends on event content rather than fixed channels (e.g. `what=fire* & where=*`).
- **Topic-based systems:** Publishers send events to named topics, and subscribers receive messages from subscribed topics (e.g. `Temperature`, `moisture`).

It is possible to add a logic layer on top of a pub-sub system to process events and produce new ones. This is the **event processing** paradigm, and can be used to perform pattern detection, correlation, and aggregation over streams of events (e.g., raising composite event $C$ when $A \rightarrow B$).

### Data Stream Management Systems (DSMS)

A **Data Stream Management System (DSMS)** treats data streams as unbounded sequences of time-varying elements where recent items reflect the current state of a system.

Unlike traditional databases, which store persistent data and run one-time queries, a DSMS executes **persistent queries** over **transient data**, emitting an output stream.

Queries in a DSMS typically connect **sources**, **operators**, and **sinks** in a Directed Acyclic Graph (DAG). An input stream enters via a **Stream-to-Relation (S2R)** operator, is transformed by **Relation-to-Relation (R2R)** operators (selection $\sigma$, projection $\pi$, join $\bowtie$, aggregation, grouping), and exits via a **Relation-to-Stream (R2S)** operator.

#### Operator Feasibility

The operation are usually performed in a incremental way using a limited **mutable state** is maintained to store intermediate results, and the value is updated as new events arrive.

The feasibility of an operator depends on whether it can be computed in a single pass over the stream with finite state, or if it requires unbounded state or multiple passes.

- **Exact in single pass with finite state:** Filters, mappings, grouping, `count`, `sum`, `min`, `max`, `avg`, and variance/standard deviation.
- **Approximate in streaming:** Order statistics and summaries such as median, quantiles/percentiles, mode, entropy, skewness, kurtosis, covariance, and correlation.
- **Unbounded state/pass impossible:** Exact total ordering and exact `distinct` over an unbounded stream require unbounded state or multiple passes, though they become tractable over bounded windows.

### Time Models

How time is modeled determines both what queries can express and how much state or latency they require.

- **Stream-only (order-based) time model:** Relies on arrival sequence rather than timestamps, supporting ordering queries ("first," "last," "before") with low latency and lower expressiveness.
- **Absolute time model:** Associates events with timestamps so queries can reason about elapsed time and durations, with moderate expressiveness and latency.
- **Interval-based time model:** Represents occurrences as spans with start and end bounds, offering high expressiveness at higher cost/latency.

The time can be represented using two different clocks:

- **Logic clock:** use an absolute time model to order events by their timestamps.
- **Physical clock:** use a stream-only time model to order events by their arrival sequence.

#### Windows

A **window** is a finite view over an unbounded stream, which can be defined by time or event count. Windows are used to limit the amount of data retained for processing. There are three main types of windows:

- **Tumbling window:** Contiguous, non-overlapping windows defined by a fixed size (time duration or event count).
- **Hopping window:** Windows of fixed size advancing by a fixed stride/interval, which may overlap (when stride is smaller than size) or leave gaps.
- **Session window:** Windows that group events based on activity, where a new window starts with the first event and it remains open until a period of inactivity (gap) is detected.

![Comparison of tumbling, hopping, and session streaming windows](assets/streaming-windows.drawio.svg)

### Performance Metrics

The performance of a streaming system is measured by:

- **Latency:** The time taken for a single operation to complete.
- **Throughput:** The rate at which operations occur.

To increase the throughput of a streaming system, it's possible to increase the processing speed (vertical scaling), add parallel processing (horizontal scaling).

A way to increase the amount of data sent per message is to use binary encoding or compression.

## Event Processing Language (EPL)

**EPL** is a SQL-like continuous query language designed for high throughput and low latency that scales vertically.

### Core Syntax

Event types are declared with a schema before writing statements:

```epl
create schema schema_name [as] (
  attribute_name attribute_type [, attribute_name attribute_type ...]
) [inherits inherited_event_type [, ...]];

```

Then, the persistent query is written as a `select` statement as:

```epl
[insert into insert_table_name]
select select_list
from stream_def [as alias_name] [, stream_def [as alias_name] ...]
[where search_conditions]
[group by grouping_expression_list]
[having grouping_search_conditions]
[output [all | first | last | snapshot] every output_rate [seconds | events]]
[order by order_by_expression_list]
[limit num_rows];

```

Predicates can appear in a `where` clause (SQL style, where events enter the query and are filtered) or inline on the stream name (event-based style, filtering before triggering query execution).

### Window Clauses

EPL provides four basic window views:

| Window Type | EPL Syntax | Behavior |
| --- | --- | --- |
| Logical sliding | `#time(time_period)` | Covers the past `time_period`. |
| Logical tumbling | `#time_batch(time_period [, reference_point] [, flow_control])` | Batches events and emits every `time_period`. |
| Physical sliding | `#length(size)` | Covers the last `size` events. |
| Physical tumbling | `#length_batch(size)` | Batches events until `size` events arrive, then emits. |

and are used in the `from` clause to define the retention of events for processing.

The `output ... every` clause defines the **reporting policy** for how often results are emitted, with four modes:

- `first`: Emits the first result at the output boundary, discarding intermediate results.
- `last`: Emits the latest result at the output boundary, discarding intermediate results.
- `all`: It suppose that the listener is stateful and emits all the results since the last output.
- `snapshot`: It suppose that the listener is stateless and emits the current window/state snapshot.

```epl
create schema TemperatureSensorEvent (sensor string, temperature double);

select sensor, avg(temperature) as avgTemp
from TemperatureSensorEvent#time(10 seconds)
group by sensor
output last every 5 seconds;
```

### Named Windows and Tables

Inline windows are private to a single statement and disappear with it. A **named window** (`create window ...`) is shared state that other statements can populate via `insert into`, read via `select`, or prune via `on <Event> delete from <Window>`.

A **context** (`create context ... initiated by ... terminated by ...`) is a persistent query construct that keep events in memory until a termination condition is met. It allows to detect unserved events.

```epl
create context CallLife
  initiated by NewCall as n
  terminated by DoorOpened(floor = n.floor, servedDir = n.dir);

context CallLife
insert into Starved
select context.n.floor as floor, context.n.dir as dir
from pattern [timer:interval(45 sec)];
```

A **table** is a stateful view over a stream that retains events. It can be created in three ways:

- `create table`: A table is created with a schema and can be populated via `insert into` or `select ... insert into`.
- `unique`: A table is created with a schema and a key expression, retaining only the latest event per key.
- `keep all`: A table is created with a schema and retains all events, but can be pruned via `on <Event> delete from <Table>`.

### Pattern Matching

EPL models patterns as **machine**, where there is a start place, one edge per operand, and on accepting place.

A partial match is represented by **tokens** that at each event can either advance to the next state or terminate and emit.

- **Sequence (`->`):** Matches when the right sub-expression occurs after the left one.
- **Repetition & termination (`every`, `every-distinct`, `[num]`, `until`):** Control instance creation, repetition counts, and termination conditions.
- **Guards (`timer:within`, `timer:withinmax`, `while`):** Constrain time windows or continuation conditions and terminate pending instances when violated.
- **Logical combinators (`and`, `or`, `not`):** Express conjunction, disjunction, and absence/negation within pattern sub-expressions.

The order of evaluation of the patterns is:

1. **guards**: `where timer:within`, `while`
2. **unary**: `every`, `not`, `every-distinct`
3. **repeat**: `[num]`, `until`
4. **and**
5. **or**
6. **followed-by**: `->`

```epl
insert into FireEvent
select s.sensor as sensor, s.smoke as smoke, t.temperature as temperature
from pattern [
  every (
    s = SmokeSensorEvent(smoke=true) ->
    t = TemperatureSensorEvent(temperature > 50, sensor = s.sensor)
  )
];

```

![FireEvent pattern automaton](assets/fire-pattern.drawio.svg)

### Streaming Joins

Unlike joins over static SQL tables, streaming joins correlate flowing events across time windows or stateful views. Once an event arrives, it is matched against the other side of the join, and if a match is found, a result is emitted. There are three types of streaming joins:

- **Stream-to-stream:** Joins two streams, retaining events in a window for matching.
- **Table-to-table:** Joins two tables, retaining the latest event per key for matching.
- **Stream-to-table:** Joins a stream with a table, uses the `unidirectional` keyword to mark the stream as the active trigger for join evaluation, while the table acts as a passive lookup state.

There are three types of joins:

- **Inner join:** Emits a result only when both sides match.
- **Left outer join:** Emits a result when the left side matches. If the right side does not match, it emits a row with `null` values for the right side.
- **Right outer join:** Emits a result when the right side matches. If the left side does not match, it emits a row with `null` values for the left side.

```epl
select *
from HallCall#time(9 sec) as h
inner join DoorOpened#time(9 sec) as d
  on h.floor = d.floor and h.dir = d.servedDir;
```

## Apache Kafka

**Apache Kafka** is a distributed, horizontally scalable topic-based event system. Producers connect to the cluster and write events to topics, while consumers read from topics independently and at their own pace.

Each message consists of a **key**, **value**, the topic is implicitly defined by the producer. The topic is divided into **partitions**, which are handled by different **brokers** in the cluster. The hash of the key determines which partition the message is written to, and messages with the same key are guaranteed to be ordered within a partition. If the key is `null`, the partition is chosen randomly per batch. The messages to the consumers also contains **metadata** such as the timestamp, the partition, and the offset.

Each partition is an append-only log of messages, where each message has a unique **offset**. The offset is used by consumers to track their position in the log and read messages independently.

The log can be configured to retain messages for a certain period of time or until a certain size is reached. Old messages can be deleted or compacted to retain only the latest value for each key.

A partition can be replicated across multiple brokers for durability, with one broker acting as the **leader** and the others as **followers**. Producers can configure the level of durability they require by setting the `acks` parameter (`0` (no wait), `1` (leader local log write), or `all` (all in-sync replicas)).

Multiple consumers can form a **consumer group** over a topic so each partition in the group is assigned to one consumer at a time, enabling parallel consumption.

Producers can buffer messages until a batch is full (`batch.size`) or a timer expires (`linger.ms`) and send all the buffered messages.

![Apache Kafka architecture with producers, partitioned replicated topic logs, and a consumer group](assets/kafka-architecture.drawio.svg)

## Apache Spark

**Apache Spark** is a distributed computing framework for processing large-scale data sets in a fault-tolerant manner. To improve performance, Spark uses RAM rather than I/O across iterations.

Spark is based on **transformations** (lazy operations that define a new RDD from an existing one) and **actions** (eager operations that trigger computation and return a result - `count`, `collect`, `take`) represented on a DAG. Transformations can be **narrow** (each output partition depends on at most one input partition - `map`, `filter`) or **wide** (output partitions depend on multiple input partitions, requiring data shuffling - `groupBy(...).sum()`, `distinct`).

Spark uses **Resilient Distributed Datasets (RDDs)** as the abstraction for distributed data, which are immutable, partitioned collections of objects that can be processed in parallel across a cluster. RDDs track their **lineage** (the transformation graph) to recompute lost partitions.

![Narrow transformations without shuffle vs wide transformations requiring a shuffle](assets/spark-narrow-vs-wide.drawio.svg)

A cluster is made up of a **Driver** (running the application) and **Executors** (running tasks on cluster nodes). Each executor has a number of **slots** (cores/CPUs) that can run tasks in parallel. The driver optimizes the DAG and schedules tasks on executors. Intermediate RDDs can be cached in memory via `.cache()` to avoid recomputation across repeated actions.

**DataFrames** are a higher-level abstraction built on top of RDDs that provide named columns and a schema (can be queried like SQL). DataFrames are compiled through the **Catalyst** optimizer, which transforms an unresolved plan into a logical plan, optimizes it, and generates physical plans via a cost model that is then converted into RDDs. DataFrames are stored using the **Tungsten** binary row format for efficient memory usage.

### Spark Structured Streaming Model

**Spark Structured Streaming** models a live data stream as an *unbounded table* that is continuously appended to. Logically, users write batch-like DataFrame/SQL queries, while physically Spark executes incremental updates while retaining only minimal intermediate state.

Streams are read via `spark.readStream` (e.g., `kafka`, file sources for `text`/`CSV`/`JSON`) and do not run until a sink is attached via `.writeStream` (e.g., `kafka`, file, `console`, or `memory`) with a checkpoint location for fault tolerance.

The output mode determines how the result table is written to the sink after each trigger:

- **Append:** Only new rows are written to the sink, and previously written rows are never changed. This mode is suitable for non-aggregating queries.
- **Update:** Only rows that have changed since the last trigger are written to the sink. This mode is suitable for aggregations and select queries (not joins).
- **Complete:** The entire result table is written to the sink after every trigger. This mode is suitable for aggregation queries only.

### Windowing and Watermarking

Spark allows creating windows over event-time streams to perform aggregations and joins over finite subsets of data. Windows can be defined by time or event count, and can be **tumbling**, **hopping**, or **session** windows.

In an asynchronous streaming system, events can arrive out-of-order due to network delays. To handle this, Spark uses **watermarking** (`.withWatermark("ts", delay)`) to introduce a threshold $T$ for how late events can arrive and still be considered for processing.

The system tracks the maximum event time $M$ seen so far and the events track the event time $E$. If $M - E < T$, the event is considered on-time and is processed, otherwise it is dropped as too late.

![Spark Structured Streaming event-time watermarking accepting on-time events and dropping late ones](assets/spark-watermarking.drawio.svg)

### Spark Streaming Joins

Spark supports joins over streaming DataFrames with some constraints:

- **Stream-to-stream joins:** Correlate two streaming DataFrames (including self-joins to express temporal sequence/window conditions), using watermarks and time constraints to bound join state and allow outer joins.
- **Stream-to-static joins:** Joining a streaming DataFrame with a static DataFrame is stateless and supports only `inner` and `left_outer` joins (not `right_outer` or full `outer`).

## Streaming Data Science

Classical machine learning assumes data is *independent and identically distributed (i.i.d.)*, an assumption that breaks down in evolving streams where changes degrade model accuracy. Non-identical distributions appear as **drifts** (non-stationarity / temporal distribution shifts), while non-independent data exhibits **temporal dependence**.

## Time Series Analytics

A **time series** is a sequence of observations on one or more quantitative variables collected regularly over time. The data collected has a **temporal dependency**, meaning that the value of a variable at time $t$ depends on its past values.

Events stream are *irregular* as they are observation of the phenomena of interest that can be fired at random interval.

### Stationarity

**Stationarity** is a property of a time series where its statistical properties (mean, variance, autocorrelation) do not change over time.

A stochastic process $\{X_t\}$ is **strictly (strongly) stationary** if its unconditional joint cumulative distribution function is invariant under time shifts:

$$F_X(t_1, \dots, t_k) = F_X(t_{1+\tau}, \dots, t_{k+\tau}) \forall \tau, k$$

Usually data present non-stationary behaviors like:

- **Trend:** A long-term increase or decrease in the mean of the series.
- **Seasonality:** A repeating pattern in the series that occurs at regular intervals.

The perfect stationary series is the **white noise**, which is a sequence of independent and identically distributed random variables with zero mean and constant variance.

#### Stationarity Testing

It's possible to test the stationarity of a time series using the **unit root test**, null which check whether the value of the series is dependent on its past values plus some random noise:

$$y_t = \phi y_{t-1} + \epsilon_t$$

where $\epsilon_t$ is a white noise process. If $\phi \ge 1$, the series has a unit root and is non-stationary as there is an accumulation of shocks, while if $|\phi| < 1$, the series is stationary as the effects of past shocks decay over time.

There are two main approaches to test for stationarity:

##### Augmented Dickey-Fuller (ADF)

The **Augmented Dickey-Fuller (ADF)** suppose that the series is non-stationary (**null hypothesis** $H_0$) and tests if can be described as a random walk, meaning that it has a unit root, or as a mean-reverting process (stationary).

The null hypothesis is rejected if the `p-value` is less than the significance level (usually 0.05), meaning that the series is stationary.

##### Kwiatkowski-Phillips-Schmidt-Shin (KPSS)

The **Kwiatkowski-Phillips-Schmidt-Shin (KPSS)** test suppose that the series is stationary (**null hypothesis** $H_0$) and tests if can be described as a stationary process around a deterministic trend.

The null hypothesis is rejected if the `p-value` is less than the significance level (usually 0.05), meaning that the series is non-stationary.

### Decomposition

Decomposition is the process of breaking down a time series into its main components, such as trend $m_t$, seasonality $s_t$, and residual components $Y_t$.

The model can be:

- **Additive:** $X_t = m_t + s_t + Y_t$, where the seasonal component is independent of the trend.
- **Multiplicative:** $X_t = m_t \cdot S_t \cdot Y_t$, where the seasonal component is proportional to the trend.

#### Trend & Seasonality Removal

There are three main methods to remove the trend and the seasonality from a time series:

##### Differencing

The **differencing** method is used to remove the trend and the seasonality from a time series by taking the difference between consecutive observations.

**To remove the trend:**

Take the difference between consecutive observations to remove linear trends ($d_t = x_t - x_{t-1}$). For polynomial trends of degree $n$, $n$ differences are required.

**To remove the seasonality:**

Take the difference between observations separated by the seasonal period ($S_t = x_t - x_{t-d}$) to remove seasonal patterns.

##### Model Fitting

The **model fitting** method is used to remove the trend and the seasonality from a time series by fitting a model to the data and subtracting the fitted values from the original series.

**To remove the trend:**

Fit a polynomial regression model to the data and subtract the fitted values from the original series.

**To remove the seasonality:**

Fit a model to the seasonal component using sine and cosine functions and subtract the fitted values from the original series.

$$X_t = (\beta_0 + \beta_1 t + \beta_2 t^2 + \dots) + [\sum_{j=1}^k (a_j \cos(\lambda_j t) + \gamma_j \sin(\lambda_j t))] + Y_t$$

##### Filtering

The **filtering** method is used to remove the trend and the seasonality from a time series by applying a filter to the data.

**To remove the trend:**

Estimate the trend using a centered moving average $\hat{m}_t$ and subtract it from the original series.

$$\hat{m}_t = \begin{cases}
  \frac{x_{t-q} + x_{t-q+1} + \dots + x_{t+q-1} + x_{t+q}}{d} & \text{if } d \text{ is odd} \\
  \frac{0.5 x_{t-q} + x_{t-q+1} + \dots + x_{t+q-1} + 0.5 x_{t+q}}{d} & \text{if } d \text{ is even}
\end{cases}$$

**To remove the seasonality:**

Estimate the seasonal component using periodic averages and subtract it from the original series:

- Divide the detrended values into slices of length $d$ (the seasonal period).
- Compute the average of each slice $w_k$
- Compute the seasonal component value $s_k = w_k - \frac{1}{d}\sum_{j=1}^d w_j$ and ensure that they add to zero.
- Replace the seasonal component values in the original series with the corresponding $s_k$ values.

### Forecasting

**Forecasting** is the process of predicting future values of a time series based on its past values. The process can be described as:

```mermaid
flowchart LR
  A[Historical Data] --> B[Decomposed Components]
  B --> C[Residual Component]
  C --> D[Prediction of Residual]
  D --> E[Recomposition of Components]
  E --> F[Predicted Time Series]
```

#### Basic Forecasting Methods

Some forecasting methods for the prediction of the residual are:

- **Naïve:** Repeat the last observation
  $$\hat{y}_{t+1} = y_t$$

- **Global Average:** Use the average of all past observations
  $$\hat{y}_{t+1} = \frac{1}{N}\sum y_i$$

- **Last-$k$ Average:** Use the average of the last $k$ observations
  $$\hat{y}_{t+1} = \frac{1}{k}\sum_{i=0}^{k-1} y_{t-i}$$

- **Exponential Smoothing:** Use a weighted average of past observations with exponentially decreasing weights $\alpha$ (forgetting factor, $0 < \alpha < 1$, usually $\alpha = 2 / (\text{span} + 1)$):
  $$\hat{y}_{t+1} = \alpha y_t + (1 - \alpha)\hat{y}_t$$

- **Holt Linear Method:** Use exponential smoothing with a trend component $b_t$:
    - Level: $l_t = \alpha y_t + (1 - \alpha)(l_{t-1} + b_{t-1})$
    - Trend: $b_t = \beta(l_t - l_{t-1}) + (1 - \beta)b_{t-1}$
    - Linear forecast: $\hat{y}_{t+h} = l_t + h b_t$
    - Exponential forecast: $\hat{y}_{t+h} = l_t (b_t)^h$

- **Holt-Winters Method:** Use Holt's linear method with a seasonal component $s_t$:
    - Level: $l_t = \alpha(y_t - s_{t-d}) + (1 - \alpha)(l_{t-1} + b_{t-1})$
    - Trend: $b_t = \beta(l_t - l_{t-1}) + (1 - \beta)b_{t-1}$
    - Seasonality: $s_t = \gamma(y_t - l_{t-1} - b_{t-1}) + (1 - \gamma)s_{t-d}$
    - Forecast: $\hat{y}_{t+h} = l_t + h b_t + s_{t+h-d}$

#### ARMA Models

The predictability of a model depends on the **temporal dependence** of the series, which can be measured:

- **Autocorrelation (ACF)**: Measures the correlation between a time series $X_t$ and its lagged values $X_{t-k}$.
- **Partial autocorrelation (PACF)**: Measures the correlation between $X_t$ and $X_{t-k}$ after removing the effects of intermediate lags $X_{t-1}, \dots, X_{t-k+1}$.

There are two basic types of models for time series forecasting:

- **Autoregressive (AR) models:** The current value of the series is a linear combination of its past $p$ values and a random error term (cut-off PACF after lag $p$):
$$y_t = c + \sum_{i=1}^p \phi_i y_{t-i} + \epsilon_t$$

- **Moving Average (MA) models:** The current value of the series is a linear combination of past $q$ random error terms (cut-off ACF after lag $q$):
$$y_t = \sum_{j=1}^q \theta_j \epsilon_{t-j}$$

Those two models can be combined into an **ARMA(p,q)** model:
$$y_t = c + \sum_{i=1}^p \phi_i y_{t-i} + \sum_{j=1}^q \theta_j \epsilon_{t-j}$$

By adding a differencing operator $\Delta^d$ to the ARMA model, we get the **ARIMA(p,d,q)** model:
$$\Delta^d y_t = c + \sum_{i=1}^p \phi_i \Delta^d y_{t-i} + \sum_{j=1}^q \theta_j \epsilon_{t-j}$$

where:

- $\Delta^d y_t = y_t - y_{t-d}$ is the $d$-th order difference operator.

To incorporate seasonality, we extend the ARIMA model to **SARIMA(p,d,q)(P,D,Q)S**:

$$y_t = c + \sum_{i=1}^p \phi_i \Delta^d y_{t-i} + \sum_{j=1}^q \theta_j \epsilon_{t-j} + \sum_{k=1}^P \Phi_k \Delta^D y_{t-Sk} + \sum_{l=1}^Q \Theta_l \epsilon_{t-Sl}$$

where:

- $S$ is the seasonal period.
- $\Phi_1, \dots, \Phi_P$ are the seasonal autoregressive parameters.
- $\Theta_1, \dots, \Theta_Q$ are the seasonal moving average parameters.
- $D$ is the seasonal differencing order.

In case of exogenous regressors, we can extend the SARIMA model to **SARIMAX(p,d,q,r)(P,D,Q)S**:

$$y_t = c + \sum_{i=1}^p \phi_i \Delta^d y_{t-i} + \sum_{j=1}^q \theta_j \epsilon_{t-j} + \sum_{k=1}^P \Phi_k \Delta^D y_{t-Sk} + \sum_{l=1}^Q \Theta_l \epsilon_{t-Sl} + \sum_{m=1}^r \beta_m x_{t-m}$$

where:

- $x_{t-m}$ are the exogenous values at time $t-m$.
- $\beta_1, \dots, \beta_r$ are the regression coefficients for the exogenous regressors.

### Prophet

Meta's **Prophet** is a forecasting tool that treats forecasting as additive curve-fitting:

$$y(t) = g(t) + s(t) + h(t) + \epsilon_t$$

**Growth $g(t)$:**

This function models the trend of the time series. There can be *changepoints* $a(t)^T$ detected automatically or specified manually, where the trend can change abruptly. The growth can be defined piecewise. The growth function can be modeled as:

- Linear growth: $g(t) = (k + a(t)^T \delta) t + (m + a(t)^T \gamma)$
- Logistic growth: $g(t) = \frac{C(t)}{1 + \exp(-(k + a(t)^T \delta)(t - (m + a(t)^T \gamma)))}$ where $C(t)$ prevents infinite grow or negative values.

**Seasonality $s(t)$:**

This function models the periodic patterns in the time series. Prophet uses Fourier series to model seasonality, which allows for flexible and smooth seasonal patterns. The seasonality can be defined as:

$$s(t) = \sum_{n=1}^{N} [a_n \cos(2\pi n t / P) + b_n \sin(2\pi n t / P)]$$

where:

- $P$ is the period of the seasonality (e.g., 365.25 days for yearly seasonality)
- $N$ is the number of Fourier terms used to capture the seasonal patterns.

**Holidays & regressors $h(t)$:**

This function models the effects of holidays and special events on the time series. Prophet allows users to specify a list of holidays and their effects on the forecast. The holiday effects can be modeled as:

$$h(t) = \sum_{i=1}^{H} \beta_i Z_i(t)$$

where:

- $Z_i(t)$ is a binary indicator for the $i$-th holiday at time $t$
- $\beta_i$ is the effect of the $i$-th holiday

### Deep Learning Time Series Forecasting

Traditional time series forecasting methods have problem dealing with:

- Forecasting many individual or grouped time series
- Learn a global model
- Cold start problem (no historical data for new series)

Deep learning models can deal with these problems. One of the first solution was **DeepAR**, which uses an autoregressive recurrent neural network (RNN) to model a global model for all the time series trained on data from multiple series.

Thanks to this approach the model can deal with cold start problems and with a Monte Carlo sampling approach it can produce probabilistic forecasts.

This model uses LSTM cells to capture long-term dependencies to predict the parameters of a probability distribution for the next time point.

## Streaming Machine Learning

**Streaming Machine Learning** (SML) is used to train and deploy models on streaming data that might be evolving (no i.i.d. assumption). In SML, the model performs a prediction on each incoming observation and updates itself incrementally, rather than training on a fixed dataset.

```mermaid
flowchart TD
  subgraph Machine Learning
    direction LR
    G[Batch Data] --> H[Training Set]
    H --> I[Machine Learning Algorithm]
    G --> J[Test Set]
    J --> K[Machine Learning Model]
    I --> K
    K --> L[Prediction]
    L --> M[Final Results]
  end

  subgraph Streaming Machine Learning
    direction LR
    A[Streaming Data] --> B[Machine Learning Model]
    B --> C[Prediction]
    C --> D[Updated Model]
    D --> E[Machine Learning Algorithm]
    E --> B
    C --> F[Final Results]
  end
```

### Evaluation in Data Streams

Evaluation in streaming data is performed using **prequential evaluation**, where each incoming sample is first used to test the model and update the confusion matrix, then used to train the model incrementally.

The weight of recent behavior can be emphasized over stale history by tracking the prequential error ($PE_i$). This can be done using:

- **Sliding window:** The error is computed over a fixed-size window of the most recent samples $PE_i = \frac{1}{w} \sum_{k=i-w+1}^{i} e_k$.
- **Fading factor:** The error is computed using an exponentially weighted average of past errors $PE_i = \frac{\sum_{k=1}^{i} \alpha^{i-k} e_k}{\sum_{k=1}^{i} \alpha^{i-k}}$, where $\alpha$ is the fading factor ($0 \ll \alpha \le 1$).

In case of delayed labels, the features are tested immediately and buffered until the ground-truth labels arrive, at which point matching samples are removed from the buffer and used for incremental training.

#### Stream-Aware Metrics

The following metrics are used to evaluate the performance of a model in streaming data:

- **Kappa statistic**: Compares the accuracy of a model to a random baseline ($k = 1$ perfect, $k = 0$ random).
$$k = \frac{p - p_{\text{rand}}}{1 - p_{\text{rand}}}$$

- **Kappa-Temporal** Compares the accuracy of a model against a persistent classifier that predicts the last seen label ($k = 1$ perfect, $k = 0$ random, $k < 0$ worse than persistence).
$$k = \frac{p - p_{\text{per}}}{1 - p_{\text{per}}}$$

### Concept Drift

**Concept drift** is a change in the underlying distribution of the data over time, which can lead to a decrease in model performance if not addressed.

Given an input sequence $X_t$ and a target variable $y$, the probability of $X_t$ being an instance of class $y$ is given by the the Bayes theorem:

$$P(y | X_t) = \frac{P(y)\,P(X_t | y)}{P(X_t)}$$

The possible type of drifts are:

- **Data / virtual concept drift:** Changes in the input distribution (prior probability $P(y)$ or likelihood $P(X_t | y)$). This doesn't necessarily change the decision boundary.
- **Real / concept drift:** Changes in the input distribution that changes the posterior mapping $P(y | X_t)$ and shifts the decision boundary.

The change can be abrupt, gradual, incremental, or recurrent.

Other types of drifts include:

- **Feature drift:** Changes in the relevance of features over time.
- **Feature evolution:** Changes in the feature space, such as new features appearing or old features disappearing.
- **Concept evolution:** Changes in the target variable, such as new classes appearing or old classes disappearing.

#### Data Drift Detection

To detect a data drift, we need to monitor the input distribution over time.

```mermaid
flowchart LR
  A[Data Stream] --> B[Classifier]
  B --> C[Predictions]
  A --> D[Input Distribution Monitoring]
  D -->|Drift Detected| E[Classifier Update]
  E --> B
```

The detection is performed in a two-sided manner, where we monitor the input distribution and raise an alarm when it changes significantly:

##### CUSUM

Tracks the cumulative positive and negative deviations of the input $x_t$ from its expected value $\hat{x}$, adjusted by a slack parameter $v$. An alarm is raised when the deviation exceeds a predefined threshold $h$.

```python
g_plus_t = max(0.0, g_plus_prev + (x_t - x_ref) - v)
g_minus_t = max(0.0, g_minus_prev - (x_t - x_ref) - v)

if max(g_plus_t, g_minus_t) > h:
    raise Alarm()
```

##### Page-Hinkley

Detects a shift in the mean of a Gaussian signal by tracking the cumulative sum $g_t$ (with slack $v$ and reference $\hat{x}$) against its running extremum $G_t$, raising an alarm when the gap exceeds threshold $h$.

```python
g_t = g_prev + (x_t - x_hat) - v
G_t = min(g_t, G_prev)
if g_t - G_t > h:
    raise Alarm()

g_down_t = g_down_prev - (x_t - x_hat) - v
G_down_t = max(g_down_t, G_down_prev)
if G_down_t - g_down_t > h:
    raise Alarm()

```

#### Concept Drift Detection

To detect a concept drift, we need to monitor the model's performance over time.

```mermaid
flowchart LR
  A[Data Stream] --> B[Classifier]
  B --> C[Predictions]
  C --> D[Performance Monitoring]
  D -->|Drift Detected| E[Classifier Update]
  E --> B
```

The detection is done in a one-sided manner, where we monitor the error rate of the model and raise an alarm when it exceeds a certain threshold:

##### Drift Detection Method (DDM)

Tracks the error rate $p_t$ and its standard deviation $\sigma_t$ over time. Compares the current bound $p_t + \sigma_t$ against the lowest recorded bound $p_{\min} + \sigma_{\min}$ to trigger warning (2σ) and drift (3σ) signals.

```python
p_t = error_count / total_count
sigma_t = sqrt(p_t * (1 - p_t) / total_count)

if p_t + sigma_t < p_min + sigma_min:
    p_min = p_t
    sigma_min = sigma_t

if p_t + sigma_t > p_min + 3 * sigma_min:
    raise Drift()
elif p_t + sigma_t > p_min + 2 * sigma_min:
    raise Warning()
```

##### Early Drift Detection Method (EDDM)

Tracks the distance ($p_t$ and it's standard deviation $s_t$) between consecutive classification errors, rising during learning and dropping on drift. It keeps monitoring the ratio of the current bound $p_t + 2 s_t$ against the highest recorded bound $p'_{\max} + 2 s'_{\max}$ to trigger warning and drift signals.

```python
p_t = mean(error_distances)
s_t = sqrt(p_t * (1 - p_t) / n_errors)

if p_t + 2 * s_t > p_prime_max + 2 * s_prime_max:
    p_prime_max = p_t
    s_prime_max = s_t

ratio = (p_t + 2 * s_t) / (p_prime_max + 2 * s_prime_max)
if ratio < drift_threshold:
    raise Drift()
elif ratio < warning_threshold:
    raise Warning()
```

##### Adaptive Sliding Window (ADWIN)

Maintains a variable-length sliding window of errors. It splits the window into two subwindows $W_0$ and $W_1$ and compares their means. If the difference exceeds a threshold $\epsilon_c$, it drops stale history and raises a drift signal.

```python
window.append(x_t)
while exists_split(window, into=(W_0, W_1)):
    if abs(mean(W_0) - mean(W_1)) >= epsilon_cut(W_0, W_1, delta):
        drop(W_0)
        raise Drift()
        break
```

### Streaming Classification

Some example of classification models for streaming data include:

- **K-Nearest Neighbors with Adaptive Window (KNN-ADWIN)**: Predicts the majority class of the $k$ nearest neighbors in a sliding window.
- **Hoeffding Tree (HT)**: Incrementally builds a decision tree using the Hoeffding bound ($H(x_1) - H(x_2) > \epsilon = \sqrt{\frac{R^2 \log(1/\delta)}{2N}}$, where $x_1$ and $x_2$ are the two attributes being compared) to determine when to split nodes.
- **Hoeffding Adaptive Tree (HAT)**: Extends HT with ADWIN to detect concept drift and replace subtrees when performance degrades.

#### Ensemble

Ensembles combine multiple weak learners (models with high bias and low variance) to create a strong learner (low bias and low variance). An ensemble allows to introduce *diversity* (different models, hyperparameters, or training data), *combination* (voting or averaging), and *adaptation* (fixed or dynamic cardinality) to improve performance and robustness.

Ensemble can improve the **diversity** of the models by using different algorithms, hyperparameters, or training data:

- **Bagging:** Trains multiple weak learners on different bootstrap samples (with replacement) of the data and combines their predictions with a majority vote or averaging (e.g. Random Forest).
    - **Online Bagging:** Approximates bootstrap sampling for unbounded streams using $\text{Poisson}(\lambda)$ weights ($\lambda=1$).
    - **Adaptive Random Forest (ARF):** Flat ensemble of Hoeffding Trees using Leveraging Bagging, local random subspaces, performance-weighted votes, and ADWIN warning/background trees.
- **Boosting:** Sequentially trains weak learners, where each learner focuses on the mistakes of the previous one (e.g., AdaBoost).
- **Stacking:** Combines multiple weak learners from different algorithms.

Ensemble can improve the **combination** of the models by using different voting or averaging methods:
    - **Majority Voting:** The class with the most votes is selected.
    - **Weighted Voting:** Each model's vote is weighted by its performance.
    - **Rank Voting:** Models are ranked based on their performance, and the top-ranked models are used for voting.
    - **Abstaining Voting:** Models can abstain from voting if they are not confident in their prediction.
    - **Relational Voting:** Models can vote based on the relationships between the features and the target variable.

The architecture of the ensemble can be:

- **Flat:** All models are trained independently and combined at the end.
- **Meta-Learner:** A meta-model is trained to combine the predictions of the base models.
- **Hierarchical:** Models are organized in a hierarchy, where the predictions of lower-level models are used as input for higher-level models.
- **Network:** Models are connected in a network, where the predictions of one model can influence the predictions of another.

Ensemble can improve the **adaptation** of the models by using different cardinality strategies:

- **Fixed Cardinality:** The number of models in the ensemble is fixed and does not change over time.
- **Dynamic Cardinality:** The number of models in the ensemble can change over time, allowing the ensemble to adapt to changes in the data distribution.

### Streaming Regression

Some example of regression models for streaming data include:

- **Online KNN Regressor:** Predicts the mean, weighted mean, or median of $k$ neighbors in a sliding window.
- **HT & HAT Regressor:** Hoeffding trees that split based on the reduction of variance, with leaf models that can be mean, linear regression, or adaptive (HAT adds ADWIN subtree replacement).
- **Adaptive Model Rules (AMRules):** Rules are incrementally learned by creation or expansion via Hoeffding bounds, while drifted rules are pruned via Page-Hinkley. When a rule is triggered by an incoming instance, it predicts the target value using a linear regression model or a mean of the target values of the instances that triggered the rule.

## Continual Learning

In **Continual Learning (CL)** when a drift occurs, it is threated as a new input distribution and it adapts the models to the new distribution without forgetting past knowledge.

A data stream is divided into a sequence of i.i.d. experiences $e_1, e_2, \dots, e_T$, where each experience $e_i$ consists of a training set $D_i^{\text{train}}$ and a test set $D_i^{\text{test}}$. Each experience introduce:

- **Domain Incremental**: Input have a new input space ($p(\mathcal{X}_i) \neq p(\mathcal{X}_j)$) while the label space stays fixed ($\mathcal{Y}_i = \mathcal{Y}_j$);
- **Class Incremental**: Experiences introduce classes ($\mathcal{Y}_i \cap \mathcal{Y}_j = \emptyset$);
- **Task Incremental**: Experiences introduce distinct tasks with task IDs available at training and testing.

$$C^\text{CL} : (f_{i-1}^{\text{CL}},\, M_{i-1},\, D_i^{\text{train}},\, t_i) \longrightarrow (f_i^{\text{CL}},\, M_i)$$

where:
- $f_i^{\text{CL}}$ is the updated model
- $M_i$ is accumulated knowledge
- $D_i^{\text{train}}$ is the training set for experience $i$
- and $t_i$ is an optional task identifier.

### Evaluation Metrics

In CL is important to have a trade-off between:

- **Stability:** The ability to retain knowledge from previous experiences. Excessive stability leads to inability to learn new experiences.
- **Plasticity:** The ability to learn new knowledge from current experiences. Excessive plasticity leads to catastrophic forgetting of previous experiences.

The performance of a CL model can be evaluated using the **performance matrix** $R_{i,j}$, which measures the performance of the model on experience $e_j$ after training on experience $e_i$.

The **accuracy** of the model is given by:

$$\text{ACC}_i = \frac{1}{i}\sum_{j=1}^{i} R_{i,j}$$

The ability to *transfer knowledge* between experiences can be measured using:

- **Backward Transfer (BWT):** Learning new experiences can affect the performance on earlier experiences. A positiveBWT indicates stability, while a negative BWT indicates forgetting.
$$\text{BWT} = \frac{1}{T-1}\sum_{i=1}^{T-1}(R_{T,i} - R_{i,i})$$
- **Forward Transfer (FWT):** Learning new experiences can affect the performance on future experiences. A positive FWT indicates that learning experience $i-1$ outperforms the baseline model $\bar{b}_i$ on the next experience $i$.
$$\text{FWT} = \frac{1}{T-1}\sum_{i=2}^{T}(R_{i-1,i} - \bar{b}_i)$$

### CL Neural Network Architectures

CL Models are evaluated against three baselines and an upper bound:

- **Naïve:** Continues training directly on each new experience without protection against forgetting.
- **Cumulative:** Concatenates the current experience's training set with all prior training sets.
- **Joint (Offline):** Trains on all experiences' datasets simultaneously.

There are three main types of neural network architectures used in CL:

#### Replay Strategies

**Replay-based** strategies store and replay past experiences to mitigate forgetting.

##### Random Replay

**Random Replay** maintains a *fixed-size Random Memory* (RM) of samples from earlier experiences. During experience $i$, the model trains on the shuffled union of the current batch/data and RM, then updates RM by replacing a subset of stored patterns with a random sample from the current experience.

#### Architectural Strategies

**Architectural-based** strategies modify the network architecture to accommodate new experiences without forgetting past knowledge.

##### Multi-Head Models

**Multi-Head architectures** have a shared backbone and multiple heads, one per task. The task label is used to select the appropriate head during training and inference. Some approach uses autoencoders to select the appropriate head based on the input.

##### Progressive Neural Networks (PNN)

In **Progressive Neural Networks (PNN)** architecture each experience has its own column of neural network layers, with lateral connections from the hidden layers of previous columns for *transfer learning*. When a new experience arrives, a new column is added.

During training, the weights of the previous columns are frozen to preserve knowledge from earlier experiences.

##### Copy Weights with Re-init+ (CWR+)

**Copy Weights with Re-init+ (CWR+)** trains a shared backbone and a single head for all experiences and then freezes the backbone. When a new experience arrives, the output layer is expanded to accommodate new classes.

During training, the output layer is copied to a temporary layer, which is re-initialized to zero. After training, the value of the new classes is normalized ($cw[j] = tw[j] - avg(tw)$) and copied back to the output layer, while the values of the old classes are preserved.

#### Regularization Strategies

**Regularization-based** strategies modify the loss function to penalize changes to parameters important for prior tasks, mitigating forgetting.

##### Elastic Weight Consolidation (EWC)

**Elastic Weight Consolidation (EWC)** penalizes shifts on parameters important for earlier tasks so optimization searches for weights inside the overlap of task solution spaces. If the two tasks are conflicting, it creates a "tug-of-war" over update directions, yielding mediocre or uneven performance across tasks.

$$\mathcal{L}(\theta) = \mathcal{L}_{B}(\theta) + \sum_{i} \frac{\lambda}{2} F_{i}(\theta_{i} - \theta_{A,i}^{*})^{2}$$

where:

- $\mathcal{L}_{B}(\theta)$ is the loss for the current task $B$,
- $\theta_{A,i}^{*}$ is the optimal parameter value for task $A$,
- $F_i$ is the parameter importance for task $A$.

##### Learning without Forgetting (LwF)

**Learning without Forgetting (LwF)** uses *knowledge distillation (KD)* to preserve the outputs of the previous model on old tasks while training on new tasks. It does this by adding a distillation loss term to the current task's loss, encouraging the model to produce similar outputs for old tasks as it did before.

$$\mathcal{L}(\theta) = \lambda \mathcal{L}_\text{old}(Y_{t-1}, \hat{Y}_{t-1}) + (1 - \lambda) \mathcal{L}_\text{new}(Y_t, \hat{Y}_t) + \mathcal{R}(\theta_s, \theta_t, \theta_{t-1})$$

where:

- $\mathcal{L}_\text{old}$ is the loss for the old task used for KD,
- $\mathcal{L}_\text{new}$ is the loss for the new task,
- $Y_{t-1}$ is the true label for the old task,
- $\hat{Y}_{t-1}$ is the predicted label for the old task generated by the previous model,
- $Y_t$ is the true label for the new task,
- $\hat{Y}_t$ is the predicted label for the new task,
- $\lambda$ is a hyperparameter that controls the trade-off between the old and new tasks,
- $\mathcal{R}$ is a regularization term.

This is typically implemented using *multi-head* architectures.

#### Replay + Regularization

**Average Gradient Episodic Memory (A-GEM)** is a method that combines replay and regularization. It enforces that the average loss of the old tasks does not increase when learning a new task. It randomly samples a mini-batch from the replay buffer and computes the gradient of the loss on that mini-batch $g_{\text{ref}}$ and that of the current task $g$.

- If $g^T g_{\text{ref}} \ge 0$, $g$ and $g_{\text{ref}}$ are aligned and moving $g$ is used for the update.
- If $g^T g_{\text{ref}} = 0$, $g$ is orthogonal to $g_{\text{ref}}$ and moving $g$ does not affect the loss on the replay buffer, so $g$ is used for the update.
- If $g^T g_{\text{ref}} < 0$, $g$ and $g_{\text{ref}}$ are conflicting and moving $g$ would increase the loss on the replay buffer. In this case, $g$ is projected onto the closest orthogonal direction to $g_{\text{ref}}$ to ensure that the update does not increase the loss on the replay buffer ($g^{\text{proj}\,T} g_{\text{ref}} = 0$).
