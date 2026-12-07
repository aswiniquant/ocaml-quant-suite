open Lob_engine.Types
open Lob_engine.Book

let run_simulation (n_orders : int) : book * int * float =
  let rec loop idx book total_trades =
    if idx >= n_orders then (book, total_trades)
    else
      let side = if idx mod 2 = 0 then Buy else Sell in
      let offset = (idx * 7) mod 5 in
      let price =
        match side with
        | Buy -> 10000 - offset
        | Sell -> 10002 + offset
      in
      let qty = 10 + ((idx * 3) mod 20) in
      let ord =
        {
          id = idx + 1;
          side;
          price;
          qty;
          remaining_qty = qty;
        }
      in
      let next_book, trades = submit_order book ord in
      loop (idx + 1) next_book (total_trades + List.length trades)
  in
  let t0 = Sys.time () in
  let final_book, total_trades = loop 0 empty_book 0 in
  let elapsed = Sys.time () -. t0 in
  (final_book, total_trades, elapsed)

let () =
  let n = 50_000 in
  let book, total_trades, elapsed = run_simulation n in
  let safe_elapsed = if elapsed <= 0.0 then 1e-9 else elapsed in
  let throughput = float_of_int n /. safe_elapsed in
  let avg_ns = (safe_elapsed /. float_of_int n) *. 1e9 in
  let opt_int = function None -> "None" | Some v -> string_of_int v in
  let opt_float = function None -> "None" | Some v -> Printf.sprintf "%.2f" v in
  Printf.printf "=== OCaml-Matching-Engine Simulation ===\n";
  Printf.printf "Orders processed : %d\n" n;
  Printf.printf "Trades executed  : %d\n" total_trades;
  Printf.printf "Elapsed time     : %.4f s\n" elapsed;
  Printf.printf "Throughput       : %.0f orders/sec (%.1f ns/order)\n" throughput avg_ns;
  Printf.printf "Best Bid / Ask   : %s / %s\n" (opt_int (best_bid book)) (opt_int (best_ask book));
  Printf.printf "Spread / Mid     : %s / %s\n" (opt_int (spread book)) (opt_float (mid_price book));
  Printf.printf "Book Imbalance   : %s\n" (opt_float (book_imbalance book))
