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
