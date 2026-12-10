open Lob_engine.Sim

let run_benchmark (num_events : int) : unit =
  let cfg = default_config ~seed:42 ~num_events () in
  let t0 = Sys.time () in
  let _, _, rep = run_simulation cfg in
  let elapsed = Sys.time () -. t0 in
  let rate =
    if elapsed > 0.0 then float_of_int num_events /. elapsed else 0.0
  in
  Printf.printf
    "Scale=%6d | Time=%.4fs | Throughput=%8.0f events/s | Trades=%5d | OTR=%.2f | Spread=%s | Mid=%s | Invariants=%b\n%!"
    num_events elapsed rate rep.trade_count rep.order_to_trade_ratio
    (match rep.mean_spread with Some s -> Printf.sprintf "%.2f" s | None -> "N/A")
    (match rep.final_mid with Some m -> Printf.sprintf "%.2f" m | None -> "N/A")
    rep.invariants_ok

let () =
  print_endline "=== OCaml-LOB-Engine (Price-Indexed IntMap + FIFO Queues): Multi-Scale Benchmark ===";
  flush stdout;
  run_benchmark 500;
  run_benchmark 2_000;
  run_benchmark 10_000;
  run_benchmark 50_000;
  print_endline "";
  print_endline "Complexity Analysis (Post-Upgrade):";
  print_endline "- Price levels stored in balanced binary search trees (IntMap) -> O(log P) best bid/ask & level lookup.";
  print_endline "- Order-ID index (IntMap) -> O(log M) lookup for cancel_order and modify_order.";
  print_endline "- Aggregated price_level total_qty -> O(1) top-of-book depth, imbalance, and microprice."
