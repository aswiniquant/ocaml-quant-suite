open Types
open Book

type execution_preview = {
  requested_qty : int;
  fillable_qty : int;
  notional : float;
  vwap : float option;
  worst_price : price option;
}

let cumulative_bid_depth (book : book) (max_ticks_below_best : int) : int =
  if max_ticks_below_best < 0 then 0
  else
    match best_bid book with
    | None -> 0
    | Some top_p ->
        let floor_p = top_p - max_ticks_below_best in
        IntMap.fold
          (fun p (lvl : price_level) acc ->
            if p >= floor_p && p <= top_p then acc + lvl.total_qty else acc)
          book.bids 0

let cumulative_ask_depth (book : book) (max_ticks_above_best : int) : int =
  if max_ticks_above_best < 0 then 0
  else
    match best_ask book with
    | None -> 0
    | Some top_p ->
        let ceiling_p = top_p + max_ticks_above_best in
        IntMap.fold
          (fun p (lvl : price_level) acc ->
            if p >= top_p && p <= ceiling_p then acc + lvl.total_qty else acc)
          book.asks 0

let preview_buy_execution (book : book) (limit_price : price option) (target_qty : int) :
    execution_preview =
  let rec walk rem_qty notional filled worst asks_map =
    if rem_qty <= 0 then (filled, notional, worst)
    else
      match IntMap.min_binding_opt asks_map with
      | None -> (filled, notional, worst)
      | Some (p, lvl) ->
          if not (can_match_buy_at limit_price p) then (filled, notional, worst)
          else
            let take = min rem_qty lvl.total_qty in
            let next_notional = notional +. (float_of_int (take * p)) in
            walk (rem_qty - take) next_notional (filled + take) (Some p)
              (IntMap.remove p asks_map)
  in
  if target_qty <= 0 then
    { requested_qty = target_qty; fillable_qty = 0; notional = 0.0; vwap = None; worst_price = None }
  else
    let filled, notional, worst = walk target_qty 0.0 0 None book.asks in
    let vwap = if filled > 0 then Some (notional /. float_of_int filled) else None in
    { requested_qty = target_qty; fillable_qty = filled; notional; vwap; worst_price = worst }

let preview_sell_execution (book : book) (limit_price : price option) (target_qty : int) :
    execution_preview =
  let rec walk rem_qty notional filled worst bids_map =
    if rem_qty <= 0 then (filled, notional, worst)
    else
      match IntMap.max_binding_opt bids_map with
      | None -> (filled, notional, worst)
      | Some (p, lvl) ->
          if not (can_match_sell_at limit_price p) then (filled, notional, worst)
          else
            let take = min rem_qty lvl.total_qty in
            let next_notional = notional +. (float_of_int (take * p)) in
            walk (rem_qty - take) next_notional (filled + take) (Some p)
              (IntMap.remove p bids_map)
  in
  if target_qty <= 0 then
    { requested_qty = target_qty; fillable_qty = 0; notional = 0.0; vwap = None; worst_price = None }
  else
    let filled, notional, worst = walk target_qty 0.0 0 None book.bids in
    let vwap = if filled > 0 then Some (notional /. float_of_int filled) else None in
    { requested_qty = target_qty; fillable_qty = filled; notional; vwap; worst_price = worst }

let slippage_bps ~(side : side) ~(arrival_mid : float) ~(exec_vwap : float) : float option =
  if arrival_mid <= 0.0 then None
  else
    let signed_diff =
      match side with
      | Buy -> exec_vwap -. arrival_mid
      | Sell -> arrival_mid -. exec_vwap
    in
    Some (10_000.0 *. signed_diff /. arrival_mid)

let total_traded_volume (trades : trade list) : int =
  List.fold_left (fun acc (t : trade) -> acc + t.qty) 0 trades

let trade_vwap (trades : trade list) : float option =
  let total_qty, total_notional =
    List.fold_left
      (fun (q_acc, n_acc) (t : trade) ->
        (q_acc + t.qty, n_acc +. (float_of_int (t.qty * t.price))))
      (0, 0.0) trades
  in
  if total_qty <= 0 then None else Some (total_notional /. float_of_int total_qty)
