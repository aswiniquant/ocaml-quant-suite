open Lob_engine.Types
open Lob_engine.Book

let () =
  let s1 = { id = 1; side = Sell; price = 100; qty = 30; remaining_qty = 30 } in
  let b1 = { id = 2; side = Buy; price = 100; qty = 50; remaining_qty = 50 } in
  let book1, trades1 = submit_order empty_book s1 in
  assert (trades1 = []);
  let book2, trades2 = submit_order book1 b1 in
  assert (trades2 = [ { price = 100; qty = 30; buy_id = 2; sell_id = 1 } ]);
  assert (book2.asks = []);
  assert (
    book2.bids
    = [ { id = 2; side = Buy; price = 100; qty = 50; remaining_qty = 20 } ]);

(* Test 3: Strict price priority on out-of-order bid arrivals *)
  let b10 = { id = 10; side = Buy; price = 100; qty = 5; remaining_qty = 5 } in
  let b11 = { id = 11; side = Buy; price = 103; qty = 5; remaining_qty = 5 } in
  let b12 = { id = 12; side = Buy; price = 101; qty = 5; remaining_qty = 5 } in
  let book3, _ = submit_order empty_book b10 in
  let book3, _ = submit_order book3 b11 in
  let book3, _ = submit_order book3 b12 in
  assert (List.map (fun (o : order) -> o.price) book3.bids = [ 103; 101; 100 ]);

  (* Test 4: Strict FIFO time priority at identical ask price *)
  let a20 = { id = 20; side = Sell; price = 105; qty = 4; remaining_qty = 4 } in
  let a21 = { id = 21; side = Sell; price = 105; qty = 6; remaining_qty = 6 } in
  let a22 = { id = 22; side = Sell; price = 104; qty = 3; remaining_qty = 3 } in
  let book4, _ = submit_order empty_book a20 in
  let book4, _ = submit_order book4 a21 in
  let book4, _ = submit_order book4 a22 in
  let sweep_buy = { id = 23; side = Buy; price = 105; qty = 5; remaining_qty = 5 } in
  let book5, sweep_trades = submit_order book4 sweep_buy in
  assert (
    sweep_trades = [
      { price = 104; qty = 3; buy_id = 23; sell_id = 22 };
      { price = 105; qty = 2; buy_id = 23; sell_id = 20 };
    ]);
  assert (
    book5.asks = [
      { id = 20; side = Sell; price = 105; qty = 4; remaining_qty = 2 };
      { id = 21; side = Sell; price = 105; qty = 6; remaining_qty = 6 };
    ]);

(* Test 5: Top-of-book queries and order cancellation *)
  assert (best_bid empty_book = None);
  assert (best_ask empty_book = None);
  assert (best_bid book3 = Some 103);
  assert (best_ask book5 = Some 105);
  let book3_after_cancel = cancel_order book3 11 in
  assert (best_bid book3_after_cancel = Some 101);
  assert (List.map (fun (o : order) -> o.id) book3_after_cancel.bids = [ 12; 10 ]);

(* Test 6: Spread, mid-price, and top-of-book imbalance *)
  assert (spread empty_book = None);
  assert (mid_price empty_book = None);
  assert (book_imbalance empty_book = None);
  let two_sided, _ = submit_order book5 { id = 30; side = Buy; price = 101; qty = 12; remaining_qty = 12 } in
  assert (spread two_sided = Some 4);
  assert (mid_price two_sided = Some 103.0);
  (* Top bid qty = 12 @ 101; top ask qty = 2 + 6 = 8 @ 105 -> (12 - 8) / (12 + 8) = 0.2 *)
  assert (book_imbalance two_sided = Some 0.2);

(* Test 7: Cancel/Replace (modify_order) FIFO preservation vs reset *)
  let b_mod, mod_trades1 = modify_order book5 20 105 1 in
  assert (mod_trades1 = []);
  (* Reducing order 20 qty from 2 -> 1 at 105 keeps it ahead of order 21 *)
  assert (List.map (fun (o : order) -> (o.id, o.remaining_qty)) b_mod.asks = [ (20, 1); (21, 6) ]);
  let b_mod2, mod_trades2 = modify_order b_mod 20 105 4 in
  assert (mod_trades2 = []);
  (* Increasing order 20 qty from 1 -> 4 at 105 resets FIFO behind order 21 *)
  assert (List.map (fun (o : order) -> (o.id, o.remaining_qty)) b_mod2.asks = [ (21, 6); (20, 4) ]);




  print_endline "All LOB matching tests passed!"
