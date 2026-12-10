open Lob_engine.Types
open Lob_engine.Book
open Lob_engine.Analytics
open Lob_engine.Sim

let assert_true msg cond =
  if not cond then failwith ("FAIL: " ^ msg)

let assert_approx msg expected actual tol =
  if Float.abs (expected -. actual) > tol then
    failwith
      (Printf.sprintf "FAIL (%s): expected %.6f, got %.6f" msg expected actual)

let () =
  (* 1. Empty book & invariant checks *)
  assert_true "empty book invariants" (Result.is_ok (check_invariants empty_book));
  assert_true "empty best_bid" (best_bid empty_book = None);
  assert_true "empty best_ask" (best_ask empty_book = None);
  assert_true "empty spread" (spread empty_book = None);
  assert_true "empty mid_price" (mid_price empty_book = None);
  assert_true "empty microprice" (microprice empty_book = None);

  (* 2. Reject invalid quantities, prices, and duplicate IDs *)
  let bad_qty = { id = 1; side = Buy; kind = Limit (100, GTC); qty = 0 } in
  assert_true "reject qty <= 0"
    (submit_order empty_book bad_qty = Error Invalid_quantity);

  let bad_price = { id = 2; side = Buy; kind = Limit (-5, GTC); qty = 10 } in
  assert_true "reject price <= 0"
    (submit_order empty_book bad_price = Error Invalid_price);

  let b1 = { id = 10; side = Buy; kind = Limit (100, GTC); qty = 50 } in
  let b2 = { id = 11; side = Buy; kind = Limit (102, GTC); qty = 30 } in
  let b3 = { id = 12; side = Buy; kind = Limit (102, GTC); qty = 20 } in
  let a1 = { id = 20; side = Sell; kind = Limit (105, GTC); qty = 40 } in
  let a2 = { id = 21; side = Sell; kind = Limit (108, GTC); qty = 60 } in

  let bk1, _ = Result.get_ok (submit_order empty_book b1) in
  let bk2, _ = Result.get_ok (submit_order bk1 b2) in
  let bk3, _ = Result.get_ok (submit_order bk2 b3) in
  let bk4, _ = Result.get_ok (submit_order bk3 a1) in
  let bk5, _ = Result.get_ok (submit_order bk4 a2) in
  assert_true "populated book invariants" (Result.is_ok (check_invariants bk5));

  let dup_req = { id = 11; side = Buy; kind = Limit (101, GTC); qty = 10 } in
  assert_true "reject duplicate order_id"
    (submit_order bk5 dup_req = Error Duplicate_order_id);

  (* 3. Microstructure & execution preview analytics *)
  (* Best bid = 102 with qty 30 + 20 = 50; best ask = 105 with qty 40 *)
  assert_true "best_bid = 102" (best_bid bk5 = Some 102);
  assert_true "best_ask = 105" (best_ask bk5 = Some 105);
  assert_true "spread = 3" (spread bk5 = Some 3);
  assert_approx "mid_price = 103.5" 103.5 (Option.get (mid_price bk5)) 1e-9;
  (* microprice = (40*102 + 50*105) / 90 = (4080 + 5250) / 90 = 9330 / 90 = 103.666667 *)
  assert_approx "microprice" (9330.0 /. 90.0) (Option.get (microprice bk5)) 1e-6;
  assert_true "cum ask depth within 3 ticks = 100"
    (cumulative_ask_depth bk5 3 = 100);

  let prev_buy_70 = preview_buy_execution bk5 None 70 in
  assert_true "preview fillable = 70" (prev_buy_70.fillable_qty = 70);
  (* 40 @ 105 + 30 @ 108 = 4200 + 3240 = 7440; vwap = 7440 / 70 *)
  assert_approx "preview vwap" (7440.0 /. 70.0) (Option.get prev_buy_70.vwap) 1e-6;

  let slp =
    slippage_bps ~side:Buy ~arrival_mid:103.5 ~exec_vwap:(Option.get prev_buy_70.vwap)
  in
  assert_true "positive buy slippage when buying above mid"
    (Option.get slp > 0.0);

  (* 4. FOK rejects when liquidity is insufficient without mutating book *)
  let fok_too_big = { id = 30; side = Buy; kind = Limit (108, FOK); qty = 101 } in
  assert_true "FOK rejected on insufficient depth"
    (submit_order bk5 fok_too_big = Error Insufficient_liquidity);
  assert_true "FOK rejection preserves top_level_qty"
    (top_ask_qty bk5 = 40);

  (* 5. IOC fills available liquidity up to limit and drops remainder *)
  let ioc_sweep = { id = 31; side = Buy; kind = Limit (106, IOC); qty = 55 } in
  let bk6, ioc_trades = Result.get_ok (submit_order bk5 ioc_sweep) in
  assert_true "IOC fills 40 at 105" (total_traded_volume ioc_trades = 40);
  assert_true "IOC leaves no resting buy order" (find_order bk6 31 = None);
  assert_true "best_ask advances to 108" (best_ask bk6 = Some 108);

  (* 6. FIFO queue priority & cancel/replace size reduction vs price change *)
  (* At price 102, order 11 (qty 30) precedes order 12 (qty 20).
     Reduce order 11 to 15 in place, then sell 20 @ 100 -> order 11 takes 15, order 12 takes 5 *)
  let bk7, _ = Result.get_ok (modify_order bk6 11 102 15) in
  let mkt_sell = { id = 40; side = Sell; kind = Market; qty = 20 } in
  let bk8, sell_trades = Result.get_ok (submit_order bk7 mkt_sell) in
  assert_true "two trades on sell sweep" (List.length sell_trades = 2);
  let t1 = List.nth sell_trades 0 in
  let t2 = List.nth sell_trades 1 in
  assert_true "FIFO: order 11 filled first (15)" (t1.buy_id = 11 && t1.qty = 15);
  assert_true "FIFO: order 12 filled second (5)" (t2.buy_id = 12 && t2.qty = 5);
  assert_true "post-sweep invariants hold" (Result.is_ok (check_invariants bk8));

  (* 7. Cancel non-existent order returns Order_not_found *)
  assert_true "cancel unknown id -> Order_not_found"
    (cancel_order bk8 999999 = Error Order_not_found);

  (* 8. Deterministic seeded simulation & invariant guarantee *)
  let cfg = default_config ~seed:2026 ~num_events:2_000 () in
  let _, trades_a, rep_a = run_simulation cfg in
  let _, trades_b, rep_b = run_simulation cfg in
  assert_true "simulation invariants hold" rep_a.invariants_ok;
  assert_true "simulation generates trades" (rep_a.trade_count > 0);
  assert_true "deterministic replay matches trade count"
    (List.length trades_a = List.length trades_b && rep_a.total_volume = rep_b.total_volume);

  print_endline "All LOB Engine, Analytics, and Simulator tests passed!"
