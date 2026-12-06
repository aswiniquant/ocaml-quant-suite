type side = Buy | Sell
type price = int 
type qty = int
type order_id = int 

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
