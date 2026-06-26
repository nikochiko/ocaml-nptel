(* Module 8: Monads & GADTs *)

(* Lecture 1: Monads & Option monad *)
module type Monad = sig
  type 'a t

  val return : 'a -> 'a t

  val bind : 'a t -> ('a -> 'b t) -> 'b t

  (* simple transformation on signature of f to bind form *)
  (* map f m = bind m (fun x -> return (f x)) *)
  val map : ('a -> 'b) -> 'a t -> 'b t

  (* alias for bind: *)
  val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t

  (* alias for map with different order of arguments: *)
  val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
end

(* Lecture 2 - List Monad *)
module ListM : sig
  (* my attempt at building List from scratch *)

  type 'a t = End | Link of 'a * 'a t
  include Monad with type 'a t := 'a t

  val empty : 'a t
  val cons : 'a -> 'a t -> 'a t
  val print : 'a t -> ('a -> string) -> unit

  (* alias for cons - Stdlib.List uses :: *)
  val ( ++ ) : 'a -> 'a t -> 'a t
end = struct
  type 'a t = End | Link of 'a * 'a t

  let return v = Link (v, End)

  let rec concat l1 l2 =
    match (l1, l2) with
    | l1, End -> l1
    | End, l2 -> l2
    | Link (hd, tl), l2 -> Link (hd, concat tl l2)

  let rec bind lst f =
    match lst with
    | End -> End
    | Link (v, rest) -> concat (f v) (bind rest f)

  let rec map f lst =
    match lst with
    | End -> End
    | Link (v, rest) -> Link (f v, map f rest)

  let ( let* ) = bind
  let ( let+ ) m f = map f m

  let print ls print_each =
    let ls_string : string t = map print_each ls in
    let rec join_with sep ls =
      match ls with
      | End -> ""
      | Link (hd, End) -> hd
      | Link (hd, ls') -> hd ^ sep ^ (join_with sep ls')
    in
    print_endline ("[" ^ (join_with "; " ls_string) ^ "]")

  let empty = End
  let cons hd tl = Link (hd, tl)

  let ( ++ ) = cons
end

(* Lecture 3: State Monad & GADTs *)
module type StateMonad = sig
  type state

  include Monad

  val get : state t
  val set : state -> unit t
  val run : 'a t -> state -> 'a * state
end

module State (S: sig
  type t
end) : StateMonad with type state = S.t = struct
  type state = S.t

  (*
   * the monadic type `'a t = state -> 'a * state` represents two operations
   * parameterised over state:
   * - any computation, resulting in a value of type 'a
   * - a state transformation
   *
   *)
  type 'a t = state -> 'a * state (* the stateful computation *)

  (* 'a -> 'a t *)
  let return x = fun s -> (x, s)

  (* 'a t -> ('a -> 'b t) -> 'b t *)
  let bind m f =
    fun s ->
      let (v, s') = m s in
      (f v) s'

  (*
   * in this case, map takes a pure-computation without transforming state
   *
   * ('a -> 'b) -> 'a t -> 'b t
   * i.e. ('a -> 'b) -> (state -> 'a * state) -> (state -> 'b * state)
   *
   * similarly to the explanation for monadic type 'a t,
   *   the `f : 'a -> 'b t` in bind, which expands to `'a -> state -> 'b * state`
   *   represents a computation + state transformation that is now parameterised
   *   over 'a AND state.
   *
   * the `f : 'a -> 'b` in map, in contrast doesn't have state in its parameters
   * or in its return value. it neither depends on state, nor transforms it.
   *
   * this tells us that `f` (the continuation, when used with `let+`) will not have
   * a side-effect. `set ()` inside the continuation will naturally not work.
   *
   * i added this for consistency with the MONAD signature but it does not seem
   * very useful for state monads.
   *
   *)
  let map f m =
    fun s ->
      let (v, s') = m s in
      let v' = f v in
      (v', s')

  let get = fun s -> (s, s)

  let set s' = fun _ -> ((), s')

  let run m s = m s

  let ( let* ) = bind
  let ( let+ ) f m = map m f
end


module IntState = State (struct 
  type t = int
end)
