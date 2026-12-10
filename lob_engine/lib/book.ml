open Types

module IntMap = Map.Make (Int)

type price_level = {
  level_price : price;
  total_qty : int;
  orders : order list;
}

type book = {
  bids : price_level IntMap.t;
  asks : price_level IntMap.t;
  index : (side * price) IntMap.t;
}

let empty_book : book = {
  bids = IntMap.empty;
  asks = IntMap.empty;
  index = IntMap.empty;
}

let best_bid_level (book : book) : price_level option =
  match IntMap.max_binding_opt book.bids with
  | None -> None
  | Some (_, lvl) -> Some lvl

let best_ask_level (book : book) : price_level option =
  match IntMap.min_binding_opt book.asks with
  | None -> None
  | Some (_, lvl) -> Some lvl

let best_bid (book : book) : price option =
  match best_bid_level book with
  | None -> None
  | Some lvl -> Some lvl.level_price

let best_ask (book : book) : price option =
  match best_ask_level book with
  | None -> None
  | Some lvl -> Some lvl.level_price

let spread (book : book) : int option =
  match (best_bid book, best_ask book) with
  | (Some b, Some a) -> Some (a - b)
  | _ -> None

let mid_price (book : book) : float option =
  match (best_bid book, best_ask book) with
  | (Some b, Some a) -> Some ((float_of_int (b + a)) /. 2.0)
  | _ -> None

let top_bid_qty (book : book) : int =
  match best_bid_level book with
  | None -> 0
  | Some lvl -> lvl.total_qty

let top_ask_qty (book : book) : int =
  match best_ask_level book with
  | None -> 0
  | Some lvl -> lvl.total_qty

let book_imbalance (book : book) : float option =
  match (best_bid_level book, best_ask_level book) with
  | (None, _) | (_, None) -> None
  | (Some b_lvl, Some a_lvl) ->
      let q_bid = float_of_int b_lvl.total_qty in
      let q_ask = float_of_int a_lvl.total_qty in
      let denom = q_bid +. q_ask in
      if denom <= 0.0 then None else Some ((q_bid -. q_ask) /. denom)

let microprice (book : book) : float option =
  match (best_bid_level book, best_ask_level book) with
  | (None, _) | (_, None) -> None
  | (Some b_lvl, Some a_lvl) ->
      let q_bid = float_of_int b_lvl.total_qty in
      let q_ask = float_of_int a_lvl.total_qty in
      let denom = q_bid +. q_ask in
      if denom <= 0.0 then None
      else
        let p_bid = float_of_int b_lvl.level_price in
        let p_ask = float_of_int a_lvl.level_price in
        Some (((q_ask *. p_bid) +. (q_bid *. p_ask)) /. denom)

let check_invariants (book : book) : (unit, string) result =
  let check_side expected_side map =
    IntMap.fold
      (fun key (lvl : price_level) acc ->
        match acc with
        | Error _ -> acc
        | Ok count ->
            if key <= 0 || lvl.level_price <> key then
              Error "Price level key mismatch or non-positive price"
            else if lvl.orders = [] then
              Error "Empty price level retained in map"
            else
              let sum_q, ord_cnt, ok_orders =
                List.fold_left
                  (fun (q_s, c_s, ok_s) (o : order) ->
                    let valid =
                      ok_s
                      && o.side = expected_side
                      && o.price = key
                      && o.remaining_qty > 0
                      && o.remaining_qty <= o.qty
                      && IntMap.find_opt o.id book.index = Some (expected_side, key)
                    in
                    (q_s + o.remaining_qty, c_s + 1, valid))
                  (0, 0, true) lvl.orders
              in
              if not ok_orders then
                Error "Order invariant or index consistency violation"
              else if sum_q <> lvl.total_qty then
                Error "Price level total_qty mismatch"
              else Ok (count + ord_cnt))
      map (Ok 0)
  in
  match check_side Buy book.bids with
  | Error e -> Error e
  | Ok bid_count -> (
      match check_side Sell book.asks with
      | Error e -> Error e
      | Ok ask_count ->
          if bid_count + ask_count <> IntMap.cardinal book.index then
            Error "Index cardinality does not match resting order count"
          else
            match (best_bid book, best_ask book) with
            | (Some b, Some a) when b >= a ->
                Error "Crossed resting book: best_bid >= best_ask"
            | _ -> Ok ())

let insert_into_side (ord : order) (levels : price_level IntMap.t) :
    price_level IntMap.t =
  IntMap.update ord.price
    (function
      | None ->
          Some {
            level_price = ord.price;
            total_qty = ord.remaining_qty;
            orders = [ ord ];
          }
      | Some lvl ->
          Some {
            lvl with
            total_qty = lvl.total_qty + ord.remaining_qty;
            orders = lvl.orders @ [ ord ];
          })
    levels

let can_match_buy_at (limit_price : price option) (ask_price : price) : bool =
  match limit_price with
  | None -> true
  | Some p -> p >= ask_price

let can_match_sell_at (limit_price : price option) (bid_price : price) : bool =
  match limit_price with
  | None -> true
  | Some p -> p <= bid_price

let available_buy_liquidity (limit_price : price option) (asks : price_level IntMap.t) : int =
  let exception Stop of int in
  try
    IntMap.fold
      (fun p lvl acc ->
        if can_match_buy_at limit_price p then acc + lvl.total_qty
        else raise (Stop acc))
      asks 0
  with Stop acc -> acc

let available_sell_liquidity (limit_price : price option) (bids : price_level IntMap.t) : int =
  let rec loop acc b_map =
    match IntMap.max_binding_opt b_map with
    | None -> acc
    | Some (p, lvl) ->
        if can_match_sell_at limit_price p then
          loop (acc + lvl.total_qty) (IntMap.remove p b_map)
        else acc
  in
  loop 0 bids

let rec match_level_orders
    ~(taker_side : side)
    ~(taker_id : order_id)
    (rem_qty : int)
    (orders : order list)
    (index : (side * price) IntMap.t)
    (acc_trades : trade list) :
    int * order list * int * (side * price) IntMap.t * trade list =
  if rem_qty <= 0 then
    let rem_level_qty =
      List.fold_left (fun s (o : order) -> s + o.remaining_qty) 0 orders
    in
    (0, orders, rem_level_qty, index, acc_trades)
  else
    match orders with
    | [] -> (rem_qty, [], 0, index, acc_trades)
    | (maker : order) :: rest ->
        let fill_qty = min rem_qty maker.remaining_qty in
        let tr : trade =
          match taker_side with
          | Buy -> { price = maker.price; qty = fill_qty; buy_id = taker_id; sell_id = maker.id }
          | Sell -> { price = maker.price; qty = fill_qty; buy_id = maker.id; sell_id = taker_id }
        in
        let next_taker_rem = rem_qty - fill_qty in
        let next_maker_rem = maker.remaining_qty - fill_qty in
        if next_maker_rem > 0 then
          let updated_maker = { maker with remaining_qty = next_maker_rem } in
          let rem_orders = updated_maker :: rest in
          let rem_level_qty =
            List.fold_left (fun s (o : order) -> s + o.remaining_qty) 0 rem_orders
          in
          (next_taker_rem, rem_orders, rem_level_qty, index, tr :: acc_trades)
        else
          let index' = IntMap.remove maker.id index in
          match_level_orders ~taker_side ~taker_id next_taker_rem rest index' (tr :: acc_trades)

let rec match_buy_levels
    (buy_id : order_id)
    (limit_price : price option)
    (rem_qty : int)
    (asks : price_level IntMap.t)
    (index : (side * price) IntMap.t)
    (acc_trades : trade list) :
    int * price_level IntMap.t * (side * price) IntMap.t * trade list =
  if rem_qty <= 0 then (0, asks, index, List.rev acc_trades)
  else
    match IntMap.min_binding_opt asks with
    | None -> (rem_qty, asks, index, List.rev acc_trades)
    | Some (best_p, lvl) ->
        if not (can_match_buy_at limit_price best_p) then
          (rem_qty, asks, index, List.rev acc_trades)
        else
          let next_rem, rem_orders, rem_lvl_qty, index', acc_trades' =
            match_level_orders ~taker_side:Buy ~taker_id:buy_id rem_qty lvl.orders index acc_trades
          in
          let asks' =
            match rem_orders with
            | [] -> IntMap.remove best_p asks
            | _ -> IntMap.add best_p { lvl with total_qty = rem_lvl_qty; orders = rem_orders } asks
          in
          match_buy_levels buy_id limit_price next_rem asks' index' acc_trades'

let rec match_sell_levels
    (sell_id : order_id)
    (limit_price : price option)
    (rem_qty : int)
    (bids : price_level IntMap.t)
    (index : (side * price) IntMap.t)
    (acc_trades : trade list) :
    int * price_level IntMap.t * (side * price) IntMap.t * trade list =
  if rem_qty <= 0 then (0, bids, index, List.rev acc_trades)
  else
    match IntMap.max_binding_opt bids with
    | None -> (rem_qty, bids, index, List.rev acc_trades)
    | Some (best_p, lvl) ->
        if not (can_match_sell_at limit_price best_p) then
          (rem_qty, bids, index, List.rev acc_trades)
        else
          let next_rem, rem_orders, rem_lvl_qty, index', acc_trades' =
            match_level_orders ~taker_side:Sell ~taker_id:sell_id rem_qty lvl.orders index acc_trades
          in
          let bids' =
            match rem_orders with
            | [] -> IntMap.remove best_p bids
            | _ -> IntMap.add best_p { lvl with total_qty = rem_lvl_qty; orders = rem_orders } bids
          in
          match_sell_levels sell_id limit_price next_rem bids' index' acc_trades'

let find_order (book : book) (target_id : order_id) : order option =
  match IntMap.find_opt target_id book.index with
  | None -> None
  | Some (side, p) -> (
      let map = match side with Buy -> book.bids | Sell -> book.asks in
      match IntMap.find_opt p map with
      | None -> None
      | Some lvl -> List.find_opt (fun (o : order) -> o.id = target_id) lvl.orders)

let remove_from_level_map (target_id : order_id) (p : price) (map : price_level IntMap.t) :
    price_level IntMap.t =
  IntMap.update p
    (function
      | None -> None
      | Some lvl ->
          let rem_orders = List.filter (fun (o : order) -> o.id <> target_id) lvl.orders in
          match rem_orders with
          | [] -> None
          | _ ->
              let new_total =
                List.fold_left (fun acc (o : order) -> acc + o.remaining_qty) 0 rem_orders
              in
              Some { lvl with total_qty = new_total; orders = rem_orders })
    map

let submit_order
    ?(verify_invariants = true)
    (book : book)
    (req : order_request) : (book * trade list, book_error) result =
  if req.qty <= 0 then Error Invalid_quantity
  else if IntMap.mem req.id book.index then Error Duplicate_order_id
  else
    let finalize (next_book : book) (trades : trade list) =
      if not verify_invariants then Ok (next_book, trades)
      else
        match check_invariants next_book with
        | Ok () -> Ok (next_book, trades)
        | Error msg -> Error (Invariant_violation msg)
    in
    match (req.side, req.kind) with
    | (Buy, Market) ->
        let _, next_asks, next_index, trades =
          match_buy_levels req.id None req.qty book.asks book.index []
        in
        finalize { book with asks = next_asks; index = next_index } trades
    | (Sell, Market) ->
        let _, next_bids, next_index, trades =
          match_sell_levels req.id None req.qty book.bids book.index []
        in
        finalize { book with bids = next_bids; index = next_index } trades
    | (Buy, Limit (p, FOK)) ->
        if p <= 0 then Error Invalid_price
        else if available_buy_liquidity (Some p) book.asks < req.qty then
          Error Insufficient_liquidity
        else
          let rem, next_asks, next_index, trades =
            match_buy_levels req.id (Some p) req.qty book.asks book.index []
          in
          if rem <> 0 then Error (Invariant_violation "FOK liquidity check mismatch")
          else finalize { book with asks = next_asks; index = next_index } trades
    | (Sell, Limit (p, FOK)) ->
        if p <= 0 then Error Invalid_price
        else if available_sell_liquidity (Some p) book.bids < req.qty then
          Error Insufficient_liquidity
        else
          let rem, next_bids, next_index, trades =
            match_sell_levels req.id (Some p) req.qty book.bids book.index []
          in
          if rem <> 0 then Error (Invariant_violation "FOK liquidity check mismatch")
          else finalize { book with bids = next_bids; index = next_index } trades
    | (Buy, Limit (p, IOC)) ->
        if p <= 0 then Error Invalid_price
        else
          let _, next_asks, next_index, trades =
            match_buy_levels req.id (Some p) req.qty book.asks book.index []
          in
          finalize { book with asks = next_asks; index = next_index } trades
    | (Sell, Limit (p, IOC)) ->
        if p <= 0 then Error Invalid_price
        else
          let _, next_bids, next_index, trades =
            match_sell_levels req.id (Some p) req.qty book.bids book.index []
          in
          finalize { book with bids = next_bids; index = next_index } trades
    | (Buy, Limit (p, GTC)) ->
        if p <= 0 then Error Invalid_price
        else
          let rem, next_asks, index_after_match, trades =
            match_buy_levels req.id (Some p) req.qty book.asks book.index []
          in
          let next_bids, next_index =
            if rem > 0 then
              let resting : order = {
                id = req.id;
                side = Buy;
                price = p;
                qty = req.qty;
                remaining_qty = rem;
              } in
              (insert_into_side resting book.bids, IntMap.add req.id (Buy, p) index_after_match)
            else (book.bids, index_after_match)
          in
          finalize { bids = next_bids; asks = next_asks; index = next_index } trades
    | (Sell, Limit (p, GTC)) ->
        if p <= 0 then Error Invalid_price
        else
          let rem, next_bids, index_after_match, trades =
            match_sell_levels req.id (Some p) req.qty book.bids book.index []
          in
          let next_asks, next_index =
            if rem > 0 then
              let resting : order = {
                id = req.id;
                side = Sell;
                price = p;
                qty = req.qty;
                remaining_qty = rem;
              } in
              (insert_into_side resting book.asks, IntMap.add req.id (Sell, p) index_after_match)
            else (book.asks, index_after_match)
          in
          finalize { bids = next_bids; asks = next_asks; index = next_index } trades

let cancel_order ?(verify_invariants = true) (book : book) (target_id : order_id) :
    (book, book_error) result =
  match IntMap.find_opt target_id book.index with
  | None -> Error Order_not_found
  | Some (side, p) ->
      let next_index = IntMap.remove target_id book.index in
      let next_book =
        match side with
        | Buy -> { book with bids = remove_from_level_map target_id p book.bids; index = next_index }
        | Sell -> { book with asks = remove_from_level_map target_id p book.asks; index = next_index }
      in
      if not verify_invariants then Ok next_book
      else
        match check_invariants next_book with
        | Ok () -> Ok next_book
        | Error msg -> Error (Invariant_violation msg)

let update_qty_in_level_map
    (target_id : order_id)
    (new_qty : qty)
    (p : price)
    (map : price_level IntMap.t) : price_level IntMap.t =
  IntMap.update p
    (function
      | None -> None
      | Some lvl ->
          let updated_orders =
            List.map
              (fun (o : order) ->
                if o.id = target_id then { o with qty = new_qty; remaining_qty = new_qty }
                else o)
              lvl.orders
          in
          let new_total =
            List.fold_left (fun acc (o : order) -> acc + o.remaining_qty) 0 updated_orders
          in
          Some { lvl with total_qty = new_total; orders = updated_orders })
    map

let modify_order
    ?(verify_invariants = true)
    (book : book)
    (target_id : order_id)
    (new_price : price)
    (new_qty : qty) : (book * trade list, book_error) result =
  if new_price <= 0 then Error Invalid_price
  else if new_qty <= 0 then Error Invalid_quantity
  else
    match find_order book target_id with
    | None -> Error Order_not_found
    | Some existing ->
        if existing.price = new_price && new_qty <= existing.remaining_qty then
          let next_book =
            match existing.side with
            | Buy ->
                {
                  book with
                  bids = update_qty_in_level_map target_id new_qty new_price book.bids;
                }
            | Sell ->
                {
                  book with
                  asks = update_qty_in_level_map target_id new_qty new_price book.asks;
                }
          in
          if not verify_invariants then Ok (next_book, [])
          else
            match check_invariants next_book with
            | Ok () -> Ok (next_book, [])
            | Error msg -> Error (Invariant_violation msg)
        else
          match cancel_order ~verify_invariants:false book target_id with
          | Error e -> Error e
          | Ok without_old ->
              let replacement : order_request = {
                id = existing.id;
                side = existing.side;
                kind = Limit (new_price, GTC);
                qty = new_qty;
              } in
              submit_order ~verify_invariants without_old replacement
