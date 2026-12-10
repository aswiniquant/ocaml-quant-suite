type side = Buy | Sell
type price = int
type qty = int
type order_id = int

type time_in_force =
  | GTC   (* Good-Till-Cancel: resting limit order *)
  | IOC   (* Immediate-or-Cancel: fill available liquidity, cancel remainder *)
  | FOK   (* Fill-or-Kill: fill entire qty immediately or execute nothing *)

type order_kind =
  | Limit of price * time_in_force
  | Market

type order_request = {
  id : order_id;
  side : side;
  kind : order_kind;
  qty : qty;
}

type order = {
  id : order_id;
  side : side;
  price : price;
  qty : qty;
  remaining_qty : qty;
}

type trade = {
  price : price;
  qty : qty;
  buy_id : order_id;
  sell_id : order_id;
}

type book_error =
  | Invalid_quantity
  | Invalid_price
  | Duplicate_order_id
  | Order_not_found
  | Insufficient_liquidity
  | Invariant_violation of string
