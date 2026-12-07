open Types

type book = {
  bids : order list;
  asks : order list;
}

let empty_book : book = {
    bids = [];
    asks = [];
}

let add_resting_order (book : book) (ord : order) : book =
  match ord.side with
  | Buy -> { book with bids = ord :: book.bids }
  | Sell -> { book with asks = ord :: book.asks }

let rec insert_bid (ord : order) (bids : order list) : order list =
  match bids with
  | [] -> [ ord ]
  | head :: tail ->
      if ord.price > head.price then ord :: bids
      else head :: insert_bid ord tail

let rec insert_ask (ord : order) (asks : order list) : order list =
  match asks with
  | [] -> [ ord ]
  | head :: tail ->
      if ord.price < head.price then ord :: asks
      else head :: insert_ask ord tail


let can_match (buy_order : order) (sell_order : order) : bool =
  buy_order.price >= sell_order.price

let fill_single (buy_order : order) (sell_order : order) :
    trade * order * order =
  let fill_qty = min buy_order.remaining_qty sell_order.remaining_qty in
  let tr : trade = {
    price = sell_order.price;
    qty = fill_qty;
    buy_id = buy_order.id;
    sell_id = sell_order.id;
  } in
  let updated_buy = {
    buy_order with remaining_qty = buy_order.remaining_qty - fill_qty;
  } in
  let updated_sell = {
    sell_order with remaining_qty = sell_order.remaining_qty - fill_qty;
  } in
  (tr, updated_buy, updated_sell)

let rec match_buy (buy_order : order) (asks : order list) (acc_trades : trade list) :
    order * order list * trade list =
  match asks with
  | [] -> (buy_order, [], List.rev acc_trades)
  | sell_order :: rest_asks ->
      if buy_order.remaining_qty <= 0 || not (can_match buy_order sell_order) then
        (buy_order, asks, List.rev acc_trades)
      else
        let tr, updated_buy, updated_sell = fill_single buy_order sell_order in
        let next_asks =
          if updated_sell.remaining_qty > 0 then updated_sell :: rest_asks
          else rest_asks
        in
        match_buy updated_buy next_asks (tr :: acc_trades)

let submit_order (book : book) (incoming : order) : book * trade list =
  match incoming.side with
  | Buy ->
      let final_buy, remaining_asks, trades = match_buy incoming book.asks [] in
      let next_bids =
        if final_buy.remaining_qty > 0 then insert_bid final_buy book.bids
        else book.bids
      in
      ({ bids = next_bids; asks = remaining_asks }, trades)
  | Sell ->
      let rec match_sell (sell_order : order) (bids : order list)
          (acc_trades : trade list) : order * order list * trade list =
        match bids with
        | [] -> (sell_order, [], List.rev acc_trades)
        | buy_order :: rest_bids ->
            if sell_order.remaining_qty <= 0 || not (can_match buy_order sell_order)
            then (sell_order, bids, List.rev acc_trades)
            else
              let tr, updated_buy, updated_sell =
                fill_single buy_order sell_order
              in
              let next_bids =
                if updated_buy.remaining_qty > 0 then updated_buy :: rest_bids
                else rest_bids
              in
              match_sell updated_sell next_bids (tr :: acc_trades)
      in
      let final_sell, remaining_bids, trades =
        match_sell incoming book.bids []
      in
      let next_asks =
        if final_sell.remaining_qty > 0 then insert_ask final_sell book.asks
        else book.asks
      in
      ({ bids = remaining_bids; asks = next_asks }, trades)

let rec remove_by_id (target_id : int) (orders : order list) : order list =
  match orders with
  | [] -> []
  | head :: tail ->
      if head.id = target_id then tail
      else head :: remove_by_id target_id tail

let cancel_order (book : book) (target_id : int) : book =
  {
    bids = remove_by_id target_id book.bids;
    asks = remove_by_id target_id book.asks;
  }

let best_bid (book : book) : int option =
  match book.bids with
  | [] -> None
  | head :: _ -> Some head.price

let best_ask (book : book) : int option =
  match book.asks with
  | [] -> None
  | head :: _ -> Some head.price

let spread (book : book) : int option =
  match (best_bid book, best_ask book) with
  | Some b, Some a -> Some (a - b)
  | _ -> None

let mid_price (book : book) : float option =
  match (best_bid book, best_ask book) with
  | Some b, Some a -> Some (float_of_int (b + a) /. 2.0)
  | _ -> None

let top_level_qty (orders : order list) : int =
  match orders with
  | [] -> 0
  | head :: _ ->
      let best_p = head.price in
      List.fold_left
        (fun acc (o : order) -> if o.price = best_p then acc + o.remaining_qty else acc)
        0 orders

let book_imbalance (book : book) : float option =
  match (book.bids, book.asks) with
  | [], _ | _, [] -> None
  | _ ->
      let q_bid = float_of_int (top_level_qty book.bids) in
      let q_ask = float_of_int (top_level_qty book.asks) in
      Some ((q_bid -. q_ask) /. (q_bid +. q_ask))

let find_order (book : book) (target_id : int) : order option =
  let rec search (orders : order list) =
    match orders with
    | [] -> None
    | head :: tail ->
        if head.id = target_id then Some head else search tail
  in
  match search book.bids with
  | Some _ as found -> found
  | None -> search book.asks

let rec update_qty_in_place (target_id : int) (new_qty : int) (orders : order list) : order list =
  match orders with
  | [] -> []
  | head :: tail ->
      if head.id = target_id then
        { head with qty = new_qty; remaining_qty = new_qty } :: tail
      else
        head :: update_qty_in_place target_id new_qty tail

let modify_order (book : book) (target_id : int) (new_price : int) (new_qty : int) : book * trade list =
  if new_qty <= 0 then (cancel_order book target_id, [])
  else
    match find_order book target_id with
    | None -> (book, [])
    | Some existing ->
        if existing.price = new_price && new_qty <= existing.remaining_qty then
          (* Size decrease at same price preserves FIFO time priority *)
          let updated_book =
            match existing.side with
            | Buy -> { book with bids = update_qty_in_place target_id new_qty book.bids }
            | Sell -> { book with asks = update_qty_in_place target_id new_qty book.asks }
          in
          (updated_book, [])
        else
          (* Price change or size increase resets time priority via cancel + resubmit *)
          let without_old = cancel_order book target_id in
          let replacement =
            { existing with price = new_price; qty = new_qty; remaining_qty = new_qty }
          in
          submit_order without_old replacement

