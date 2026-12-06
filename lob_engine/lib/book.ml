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
        if final_buy.remaining_qty > 0 then final_buy :: book.bids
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
        if final_sell.remaining_qty > 0 then final_sell :: book.asks
        else book.asks
      in
      ({ bids = remaining_bids; asks = next_asks }, trades)
