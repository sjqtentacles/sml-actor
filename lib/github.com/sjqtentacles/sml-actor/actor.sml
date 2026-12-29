structure Actor :> ACTOR =
struct
  (* --- low-level mailbox API (back-compat) --- *)
  type 'a mailbox = 'a Chan.chan
  fun mailbox () = Chan.channel ()
  val send = Chan.send
  val recv = Chan.recv

  (* --- scheduler state --------------------------------------------------- *)

  (* Each actor registers a `drain` function: process at most one queued
     message, returning true if a message was handled (so the scheduler knows
     progress was made this round). It is monomorphic (`bool -> bool`) so actors
     of different message types can share one ready list; the argument says
     whether an actor that is still handling a message may start another.
     Beside it sit the actor's `busy` flag, which also identifies it, and a
     `kill` thunk, so `system` can mark the actors it forgets as dead. *)
  type entry = { busy : bool ref, drain : bool -> bool, kill : unit -> unit }
  val drains : entry list ref = ref []

  (* Failures of unsupervised actors met during an `ask` inside a behavior, each
     with the `busy` flag of the actor it came from. They are raised by the
     outermost `run`, once that behavior is done. *)
  val failures : (bool ref * exn) list ref = ref []

  fun system () =
    ( List.app (fn { kill, ... } => kill ()) (!drains)
    ; drains := []
    ; failures := [] )

  (* --- actor handle ------------------------------------------------------- *)

  (* An actor handle is a record; its behavior stores a function from the
     handle back to a message handler. We tie the recursive knot with a
     single-constructor datatype rather than `withtype` (which only attaches
     to datatypes). *)
  datatype 'msg ref_ =
    Ref of { box   : 'msg Chan.chan,   (* mailbox: queued messages *)
             beh   : ('msg ref_ -> 'msg -> unit) ref,
             busy  : bool ref,         (* a message is being handled *)
             alive : bool ref }
  type 'msg behavior = 'msg ref_ -> 'msg -> unit

  fun self (a : 'msg ref_) = a
  fun isAlive (Ref a : 'msg ref_) = !(#alive a)

  fun become (Ref a : 'msg ref_) b = (#beh a) := b
  fun stop (Ref a : 'msg ref_) = (#alive a) := false

  (* tell: enqueue a message if the actor is still alive (else drop). *)
  fun tell (Ref a : 'msg ref_) msg =
    if !(#alive a) then Chan.send (#box a) msg else ()

  (* Drain one message from an actor's mailbox, dispatching to its behavior.
     `onError` decides what happens if the behavior raises. A busy actor is
     skipped unless `reenter`: its behavior called `ask`, and should finish the
     current message before it starts the next. *)
  fun makeDrain (a as Ref r : 'msg ref_) onError reenter =
    if not (!(#alive r)) orelse (!(#busy r) andalso not reenter) then false
    else
      (case (SOME (Chan.recv (#box r)) handle _ => NONE) of
           NONE => false
         | SOME msg =>
             let val was = !(#busy r)
             in
               #busy r := true;
               (!(#beh r)) a msg
                 handle e => (#busy r := was; onError (a, e));
               #busy r := was;
               true
             end)

  fun register (a : 'msg ref_) onError =
    let val Ref r = a
    in
      drains := !drains @ [{ busy = #busy r, drain = makeDrain a onError,
                             kill = fn () => stop a }]
    end

  fun spawn (b : 'msg behavior) : 'msg ref_ =
    let
      val a = Ref { box = Chan.channel (), beh = ref b,
                    busy = ref false, alive = ref true }
    in
      register a (fn (_, e) => raise e);   (* unsupervised: propagate *)
      a
    end

  fun supervise (b : 'msg behavior) : 'msg ref_ =
    let
      val a = Ref { box = Chan.channel (), beh = ref b,
                    busy = ref false, alive = ref true }
    in
      (* on failure, reinstate the initial behavior and keep going *)
      register a (fn (Ref r, _) => (#beh r) := b);
      a
    end

  fun inBehavior () = List.exists (fn { busy, ... } => !busy) (!drains)

  fun raiseFailure () =
    case !failures of
        [] => ()
      | (_, e) :: rest => (failures := rest; raise e)

  (* run-to-quiescence: round-robin every actor's drain until a full pass
     makes no progress (no actor had a message to handle). *)
  fun quiesce step =
    let
      fun pass () = List.foldl (fn (d, acc) => step d orelse acc) false (!drains)
      fun loop () = if pass () then loop () else ()
    in loop () end

  fun run () =
    let
      val check = if inBehavior () then (fn () => ()) else raiseFailure
    in
      check ();
      quiesce (fn { drain, ... } => drain false before check ())
    end

  (* ask/reply: a one-shot reply mailbox, message built from it, run, recv. *)
  exception NoReply

  fun ask (target as Ref t : 'msg ref_) (make : 'reply mailbox -> 'msg) : 'reply =
    let
      val reply : 'reply mailbox = mailbox ()
      val answer : 'reply option ref = ref NONE
      fun answered () =
        isSome (!answer)
        orelse ((answer := SOME (Chan.recv reply); true) handle _ => false)

      (* Inside a behavior: a failing actor must not disturb the asker, unless
         it is the reason that there is no reply. So collect the failures. *)
      fun nested delivered =
        let
          val earlier = !failures
          val () = failures := []
          fun step reenter ({ busy, drain, ... } : entry) =
            drain reenter
            handle e => (failures := !failures @ [(busy, e)]; true)
          (* The reply may have to come from an actor that is itself waiting in
             an `ask` (the asker, say). Only then does a busy actor handle a
             message early, one at a time. *)
          fun settle () =
            ( quiesce (step false)
            ; if not delivered orelse answered ()
                 orelse not (List.null (!failures)) then ()
              else if List.exists (fn d => !(#busy d) andalso step true d) (!drains)
              then settle ()
              else () )
          val () = settle ()
          val (own, others) =
            List.partition (fn (id, _) => id = #busy t) (!failures)
        in
          if answered () then failures := earlier @ !failures
          else
            case own @ others of
                [] => failures := earlier
              | (_, e) :: rest => (failures := earlier @ rest; raise e)
        end

      val inside = inBehavior ()
      val delivered = isAlive target
    in
      tell target (make reply);
      if inside then nested delivered else run ();
      if answered () then valOf (!answer) else raise NoReply
    end
end
