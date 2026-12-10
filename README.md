# OCaml-LOB-Engine (`lob_engine`)

A pure functional Limit Order Book (**LOB Engine**), deterministic seeded event-flow **LOB Simulator**, and microstructure/execution **LOB Suite** written in OCaml.

## Three-Layer Architecture

1. **LOB Engine (`lib/types.ml`, `lib/book.ml`)**
   - Integer-tick price (`int`) and quantity (`int`) representations with strict price-time (**FIFO**) priority within each price level.
   - Price levels stored in `Map.Make(Int)` (`bids` and `asks` with `total_qty` and FIFO `orders`), paired with an `order_id -> (side * price)` index map.
   - Explicit order kinds: `Limit (price, GTC | IOC | FOK)` and `Market`.
   - Explicit `result` error handling (`Invalid_quantity`, `Invalid_price`, `Duplicate_order_id`, `Order_not_found`, `Insufficient_liquidity`, `Invariant_violation`).
   - Cancel/replace semantics: reducing quantity at the same price preserves FIFO time priority; price changes or quantity increases cancel and resubmit to reset priority.
   - Formal invariant checker (`check_invariants`) verifying positive prices/quantities, non-empty price levels, `total_qty` conservation, 1-to-1 `order_id` index consistency, and non-crossed resting quotes (`best_bid < best_ask`).

2. **LOB Simulator (`lib/sim.ml`)**
   - Pure functional seeded LCG PRNG for deterministic, reproducible event streams.
   - Simulates passive `Limit (GTC)` quotes around mid-price, aggressive `Market` / `IOC` / `FOK` order flow, random cancellations, and cancel/replace modifications.
   - Collects trade counts, traded volume, order-to-trade ratio (`OTR`), FOK rejections, spread/imbalance series, and invariant status.

3. **LOB Suite (`lib/analytics.ml`, `test/test_lob_engine.ml`, `bin/main.ml`)**
   - Microstructure metrics: `spread`, `mid_price`, top-of-book `book_imbalance`, and size-weighted `microprice`.
   - Depth & execution analytics: `cumulative_bid_depth`, `cumulative_ask_depth`, non-mutating walk-the-book `preview_buy_execution` / `preview_sell_execution` (VWAP and worst fill price), `slippage_bps`, and `trade_vwap`.

## Complexity & Scaling Benchmarks

Before upgrading from flat `order list` scans to `IntMap` price levels + FIFO queues + `order_id` indexing, operations scaled as $O(N \cdot L)$ where $L$ is resting book depth. After upgrading to `IntMap` price levels and an `order_id` index, best bid/ask and index lookups operate in $O(\log P)$ / $O(\log M)$ while top-of-book depth reads in $O(1)$.

| Events | Flat List Time | `IntMap` + FIFO Time | Throughput (`IntMap`) | Trades | OTR | Mean Spread | Invariants |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 500 | 0.0175s | 0.0010s | 498,008 events/s | 137 | 3.43 | 3.19 | true |
| 2,000 | 1.2103s | 0.0034s | 587,199 events/s | 556 | 3.36 | 2.39 | true |
| 10,000 | 125.3509s | 0.0293s | 340,750 events/s | 2,953 | 3.14 | 2.22 | true |
| 50,000 | — | 0.6528s | 76,590 events/s | 15,329 | 3.01 | 2.17 | true |

## Build, Test & Run

```bash
dune build
dune runtest
dune exec lob_engine

