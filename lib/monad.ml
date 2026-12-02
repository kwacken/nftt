module type Monad = sig
  type 'a t
  val return : 'a -> 'a t
  val bind   : 'a t -> ('a -> 'b t) -> 'b t
end

module type FunctorSyntax = sig
  type 'a t
  val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
  val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
end

module type MonadSyntax = sig
  include FunctorSyntax
  val ( let@ ) : 'a t -> ('a -> 'b) t -> 'b t
  val ( and@ ) : 'a t -> 'b t -> ('a * 'b) t

  val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
  val ( and* ) : 'a t -> 'b t -> ('a * 'b) t
end

module MakeSyntax (M : Monad) : MonadSyntax with type 'a t = 'a M.t = struct
  type 'a t = 'a M.t
  let ( let* ) : 'a t -> ('a -> 'b t) -> 'b t =
    M.bind

  let ( let@ ) : 'a t -> ('a -> 'b) t -> 'b t =
    fun m k -> let* v = m in let* f = k in M.return (f v)

  let ( let+ ) : 'a t -> ('a -> 'b) -> 'b t =
    fun m f -> ( let@ ) m (M.return f)

  let ( and* ) : 'a t -> 'b t -> ('a * 'b) t =
    fun a b -> let* v = a in let* u = b in M.return (v, u)
  let ( and+ ) = ( and* )
  let ( and@ ) = ( and* )
end

module type Type = sig
  type t
end

module type Monoid = sig
  type t
  val default : t
  val compose : t -> t -> t
end

module IdM : Monad with type 'a t = 'a = struct
  type 'a t = 'a

  let return : 'a -> 'a t =
    fun x -> x

  let bind   : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f -> f m
end


module WriteT (W : Monoid) (M : Monad) = struct
  open MakeSyntax(M)

  type w = W.t
  type 'a t = ('a * W.t) M.t

  let run : 'a t -> ('a * W.t) M.t =
    fun x -> x

  let tell_with : w -> 'a -> 'a t =
    fun l a -> M.return (a, l)

  let tell : w -> unit t =
    fun t -> M.return ((), t)

  let return : 'a -> 'a t =
    fun a -> M.return (a, W.default)

  let bind   : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f ->
    let* (a, l)  = m    in
    let+ (b, l') = f a  in
    (b, W.compose l l')
end

module ReadT (R : Type) (M : Monad) = struct
  open MakeSyntax(M)

  type r = R.t
  type 'a t = R.t -> 'a M.t

  let lift : 'a M.t -> 'a t =
    fun m _ -> m

  let run : 'a t -> R.t -> 'a M.t =
    (@@)

  let ask : R.t t =
    fun r -> M.return r

  let local : (R.t -> R.t) -> 'a t -> 'a t =
    fun f m r -> m (f r)

  let return : 'a -> 'a t =
    fun a _ -> M.return a

  let bind   : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f r -> M.bind (m r) (fun a -> f a r)
end

module ErrorT (E : Type) (M : Monad) = struct
  open MakeSyntax(M)

  type e = E.t
  type 'a t = ('a, E.t) result M.t

  let lift : 'a M.t -> 'a t =
    fun m -> let* a = m in M.return (Ok(a))

  let run : 'a t -> ('a, E.t) result M.t =
    fun x -> x

  let fail : E.t -> 'a t =
    fun e -> M.return @@ Error(e)

  let return : 'a -> 'a t =
    fun a -> M.return @@ Ok(a)

  let bind   : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f ->
    let* res = m in
    match res with
    | Ok(r) -> let* res = f r in M.return res
    | Error(e) -> M.return (Error(e))
end

module StateT (S : Type) (M : Monad) = struct
  open MakeSyntax(M)

  type s = S.t
  type 'a t = S.t -> ('a * S.t) M.t

  let lift : 'a M.t -> 'a t =
    fun m s -> let* a = m in M.return (a, s)

  let run : 'a t -> S.t -> 'a M.t =
    fun m s -> let* (a, _) = m s in M.return a

  let get : S.t t =
    fun s -> M.return (s, s)

  let set : S.t -> unit t =
    fun s _ -> M.return ((), s)

  let return : 'a -> 'a t =
    fun a s -> M.return (a, s)

  let bind   : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f s -> M.bind (m s) (fun (a, s') -> f a s')
end
