# OCaml-Matching-Engine (`lob_engine`)

A pure, type-safe limit order book (LOB) and price-time (FIFO) matching engine written in OCaml as part of `ocaml-quant-suite`.

## Key Design Decisions
- **Integer Tick Arithmetic:** All prices and quantities use exact `int` values to eliminate floating-point rounding drift in order matching and spread calculations.
- **Strict Price-Time (FIFO) Priority:** Bids are ordered descending by price and asks ascending by price, with ties at identical price levels preserving arrival (FIFO) order.
- **Microstructure & Cancel/Replace Semantics:** Supports `submit_order`, `cancel_order`, `modify_order` (preserving FIFO queue position when reducing quantity at the same price, and resetting priority on price changes or size increases), `best_bid`, `best_ask`, `spread`, `mid_price`, and top-of-book `book_imbalance`.

## Build, Test & Benchmark

Run the automated test suite:

```bash
dune runtest

Run the simulation and latency/throughput benchmark:

dune exec lob_engine

Sample benchmark output (50,000 non-crossing orders):

- Throughput: 6,079 orders/sec (164,507.5 ns/order over 8.2254 s)

- Final Book State: Best Bid 10000 / Best Ask 10002, Spread 2, Mid 10001.00, Imbalance -0.14

