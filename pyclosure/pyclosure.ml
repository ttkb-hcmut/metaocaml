type ('b, 'e, 'lident, 'repr, 'ppx_expression) f_typeable = { f_typeable : 't. ('t Trx.code -> 'e) -> ('e -> 't Trx.code option) -> 'repr -> 't Type.Id.t -> ('e -> 't Trx.code option) -> ('lident -> 'ppx_expression) -> 'b }

type 'e f_leak = { f_leak : 'b. 'e list -> ('e -> 'b Trx.code) -> 'b Trx.code }

type f = { f_f : 't. 't Trx.code -> 't Trx.code }

type fu = { f_u : 't. 't Trx.code -> unit Trx.code }

type fundef

type 'e f_ku = { f_ku : 'b. ('e -> 'b Trx.code) -> 'e }

type 'e f_iu = { f_iu : 'b. 'e -> int Trx.code -> 'b Trx.code option }

type 'e f_infer_get = { f_infer_get : 'b. 'e -> int Trx.code -> 'b Trx.code option }

type 'e f_infer_make = { f_infer_make : 'b. 'e -> int Trx.code -> ('b Trx.code -> 'e) option }

type 'k f_tuple_map = { f_tuple_map : 'a. 'a Type.Id.t -> 'k -> 'a Trx.code }

type 'e f_tail = { f_tail : 't. 't Type.Id.t -> 't Trx.code -> 't Trx.code }

type bind = { bind : 'b. (unit -> 'b Trx.code) -> 'b Trx.code }

type 'e bind' = { bind' : 'b. string -> 'e -> (unit -> 'b Trx.code) -> 'b Trx.code }
