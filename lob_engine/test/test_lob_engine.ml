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
  print_endline "All LOB matching tests passed!"
