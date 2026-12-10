open Types
open Book
open Analytics

type sim_config = {
  seed : int;
  num_events : int;
  initial_mid : price;
  tick_spread_max : int;
  buy_prob : float;
  passive_prob : float;
  cancel_prob : float;
  modify_prob : float;
  min_qty : int;
  max_qty : int;
  verify_every : int;
}

type sim_report = {
  events_processed : int;
  submitted_count : int;
  canceled_count : int;
  modified_count : int;
  fok_rejected_count : int;
  trade_count : int;
  total_volume : int;
  order_to_trade_ratio : float;
  final_best_bid : price option;
  final_best_ask : price option;
  final_spread : int option;
  final_mid : float option;
  final_microprice : float option;
  mean_spread : float option;
  mean_imbalance : float option;
  invariants_ok : bool;
}

type rng = int

let make_rng (seed : int) : rng =
  let s = seed land 0x3fffffff in
  if s = 0 then 123456789 else s

let next_rng (r : rng) : rng =
  ((r * 1103515245) + 12345) land 0x3fffffff

let rand_int (r : rng) (bound : int) : int * rng =
  let r' = next_rng r in
  if bound <= 1 then (0, r') else (r' mod bound, r')

let rand_float (r : rng) : float * rng =
  let r' = next_rng r in
  (float_of_int r' /. float_of_int 0x40000000, r')

let default_config ?(seed = 42) ?(num_events = 10_000) ?(verify_every = 250) () : sim_config =
  {
    seed;
    num_events;
    initial_mid = 10_000;
    tick_spread_max = 5;
    buy_prob = 0.50;
    passive_prob = 0.55;
    cancel_prob = 0.20;
    modify_prob = 0.10;
    min_qty = 10;
    max_qty = 100;
    verify_every;
  }

let run_simulation (cfg : sim_config) : book * trade list * sim_report =
  let rec loop
      (step : int)
      (r : rng)
      (next_id : int)
      (bk : book)
      (active_ids : int array)
      (active_len : int)
      (all_trades_rev : trade list)
      (submitted : int)
      (canceled : int)
      (modified : int)
      (fok_rejected : int)
      (spread_sum : float)
      (spread_samples : int)
      (imb_sum : float)
      (imb_samples : int)
      (inv_ok : bool) =
    if step >= cfg.num_events || not inv_ok then
      let final_inv_ok = inv_ok && Result.is_ok (check_invariants bk) in
      let trades = List.rev all_trades_rev in
      let trade_count = List.length trades in
      let total_volume = total_traded_volume trades in
      let total_ops = submitted + canceled + modified in
      let otr =
        if trade_count = 0 then float_of_int total_ops
        else float_of_int total_ops /. float_of_int trade_count
      in
      let report : sim_report = {
        events_processed = step;
        submitted_count = submitted;
        canceled_count = canceled;
        modified_count = modified;
        fok_rejected_count = fok_rejected;
        trade_count;
        total_volume;
        order_to_trade_ratio = otr;
        final_best_bid = best_bid bk;
        final_best_ask = best_ask bk;
        final_spread = spread bk;
        final_mid = mid_price bk;
        final_microprice = microprice bk;
        mean_spread =
          if spread_samples > 0 then Some (spread_sum /. float_of_int spread_samples)
          else None;
        mean_imbalance =
          if imb_samples > 0 then Some (imb_sum /. float_of_int imb_samples)
          else None;
        invariants_ok = final_inv_ok;
      } in
      (bk, trades, report)
    else
      let should_verify =
        cfg.verify_every > 0 && (step + 1) mod cfg.verify_every = 0
      in
      let u_action, r1 = rand_float r in
      let u_side, r2 = rand_float r1 in
      let side = if u_side < cfg.buy_prob then Buy else Sell in
      let qty_span = max 1 (cfg.max_qty - cfg.min_qty + 1) in
      let q_off, r3 = rand_int r2 qty_span in
      let qty = cfg.min_qty + q_off in
      let ref_mid =
        match mid_price bk with
        | Some m -> int_of_float (Float.round m)
        | None -> cfg.initial_mid
      in
      let tick_off, r4 = rand_int r3 (max 1 cfg.tick_spread_max) in
      let sample_metrics bk' =
        let sp_sum', sp_cnt' =
          match spread bk' with
          | Some s -> (spread_sum +. float_of_int s, spread_samples + 1)
          | None -> (spread_sum, spread_samples)
        in
        let imb_sum', imb_cnt' =
          match book_imbalance bk' with
          | Some im -> (imb_sum +. im, imb_samples + 1)
          | None -> (imb_sum, imb_samples)
        in
        (sp_sum', sp_cnt', imb_sum', imb_cnt')
      in
      if u_action < cfg.cancel_prob && active_len > 0 then
        let idx, r5 = rand_int r4 active_len in
        let target_id = active_ids.(idx) in
        active_ids.(idx) <- active_ids.(active_len - 1);
        let active_len' = active_len - 1 in
        match cancel_order ~verify_invariants:should_verify bk target_id with
        | Ok bk' ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk' in
            loop (step + 1) r5 next_id bk' active_ids active_len' all_trades_rev
              submitted (canceled + 1) modified fok_rejected sp_s sp_c im_s im_c true
        | Error (Invariant_violation _) ->
            loop (step + 1) r5 next_id bk active_ids active_len' all_trades_rev
              submitted canceled modified fok_rejected spread_sum spread_samples imb_sum imb_samples false
        | Error _ ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk in
            loop (step + 1) r5 next_id bk active_ids active_len' all_trades_rev
              submitted canceled modified fok_rejected sp_s sp_c im_s im_c true
      else if u_action < cfg.cancel_prob +. cfg.modify_prob && active_len > 0 then
        let idx, r5 = rand_int r4 active_len in
        let target_id = active_ids.(idx) in
        match find_order bk target_id with
        | None ->
            active_ids.(idx) <- active_ids.(active_len - 1);
            let sp_s, sp_c, im_s, im_c = sample_metrics bk in
            loop (step + 1) r5 next_id bk active_ids (active_len - 1) all_trades_rev
              submitted canceled modified fok_rejected sp_s sp_c im_s im_c true
        | Some existing ->
            let new_price =
              match existing.side with
              | Buy -> max 1 (ref_mid - 1 - tick_off)
              | Sell -> ref_mid + 1 + tick_off
            in
            let new_qty = max 1 (existing.remaining_qty / 2) in
            (match modify_order ~verify_invariants:should_verify bk target_id new_price new_qty with
            | Ok (bk', trs) ->
                let sp_s, sp_c, im_s, im_c = sample_metrics bk' in
                let trades_rev' = List.rev_append trs all_trades_rev in
                loop (step + 1) r5 next_id bk' active_ids active_len trades_rev'
                  submitted canceled (modified + 1) fok_rejected sp_s sp_c im_s im_c true
            | Error (Invariant_violation _) ->
                loop (step + 1) r5 next_id bk active_ids active_len all_trades_rev
                  submitted canceled modified fok_rejected spread_sum spread_samples imb_sum imb_samples false
            | Error _ ->
                let sp_s, sp_c, im_s, im_c = sample_metrics bk in
                loop (step + 1) r5 next_id bk active_ids active_len all_trades_rev
                  submitted canceled modified fok_rejected sp_s sp_c im_s im_c true)
      else if u_action < cfg.cancel_prob +. cfg.modify_prob +. cfg.passive_prob then
        let price =
          match side with
          | Buy -> max 1 (ref_mid - 1 - tick_off)
          | Sell -> ref_mid + 1 + tick_off
        in
        let req : order_request = {
          id = next_id;
          side;
          kind = Limit (price, GTC);
          qty;
        } in
        match submit_order ~verify_invariants:should_verify bk req with
        | Ok (bk', trs) ->
            active_ids.(active_len) <- next_id;
            let sp_s, sp_c, im_s, im_c = sample_metrics bk' in
            let trades_rev' = List.rev_append trs all_trades_rev in
            loop (step + 1) r4 (next_id + 1) bk' active_ids (active_len + 1) trades_rev'
              (submitted + 1) canceled modified fok_rejected sp_s sp_c im_s im_c true
        | Error (Invariant_violation _) ->
            loop (step + 1) r4 (next_id + 1) bk active_ids active_len all_trades_rev
              submitted canceled modified fok_rejected spread_sum spread_samples imb_sum imb_samples false
        | Error _ ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk in
            loop (step + 1) r4 (next_id + 1) bk active_ids active_len all_trades_rev
              submitted canceled modified fok_rejected sp_s sp_c im_s im_c true
      else
        let agg_pick, r5 = rand_int r4 3 in
        let kind =
          match agg_pick with
          | 0 -> Market
          | 1 ->
              let p =
                match side with
                | Buy -> ref_mid + 2 + tick_off
                | Sell -> max 1 (ref_mid - 2 - tick_off)
              in
              Limit (p, IOC)
          | _ ->
              let p =
                match side with
                | Buy -> ref_mid + 2 + tick_off
                | Sell -> max 1 (ref_mid - 2 - tick_off)
              in
              Limit (p, FOK)
        in
        let req : order_request = { id = next_id; side; kind; qty } in
        match submit_order ~verify_invariants:should_verify bk req with
        | Ok (bk', trs) ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk' in
            let trades_rev' = List.rev_append trs all_trades_rev in
            loop (step + 1) r5 (next_id + 1) bk' active_ids active_len trades_rev'
              (submitted + 1) canceled modified fok_rejected sp_s sp_c im_s im_c true
        | Error Insufficient_liquidity ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk in
            loop (step + 1) r5 (next_id + 1) bk active_ids active_len all_trades_rev
              (submitted + 1) canceled modified (fok_rejected + 1) sp_s sp_c im_s im_c true
        | Error (Invariant_violation _) ->
            loop (step + 1) r5 (next_id + 1) bk active_ids active_len all_trades_rev
              submitted canceled modified fok_rejected spread_sum spread_samples imb_sum imb_samples false
        | Error _ ->
            let sp_s, sp_c, im_s, im_c = sample_metrics bk in
            loop (step + 1) r5 (next_id + 1) bk active_ids active_len all_trades_rev
              submitted canceled modified fok_rejected sp_s sp_c im_s im_c true
  in
  let r0 = make_rng cfg.seed in
  let active_ids = Array.make (max 1 cfg.num_events) 0 in
  loop 0 r0 1 empty_book active_ids 0 [] 0 0 0 0 0.0 0 0.0 0 true
