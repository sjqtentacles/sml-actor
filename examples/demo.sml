(* demo.sml - worked example of the sml-actor cooperative actor model: a
   counter actor driven by tell/run/ask, a `become` behavior swap, a
   `supervise`d actor that swallows an exception, and the low-level mailbox
   API. Deterministic: no wall-clock, no unseeded randomness, identical
   output on every run and both compilers. *)

val () = Actor.system ()   (* reset scheduler state *)

(* --- counter actor: tell, run, ask --- *)
datatype cmsg = Inc | Add of int | Get of int Actor.mailbox

val state = ref 0
val counter = Actor.spawn (fn self => fn m =>
  case m of
      Inc     => state := !state + 1
    | Add k   => state := !state + k
    | Get rep => Actor.send rep (!state))

val () = Actor.tell counter Inc
val () = Actor.tell counter (Add 10)
val () = Actor.run ()
val total = Actor.ask counter (fn rep => Get rep)
val () = print ("counter total = " ^ Int.toString total ^ "\n")

(* --- become: swap behavior after the first message --- *)
datatype bmsg = Ping

val becomeLog = ref ([] : string list)
val a = Actor.spawn (fn self => fn Ping =>
  ( becomeLog := "first" :: !becomeLog
  ; Actor.become self (fn _ => fn Ping => becomeLog := "second" :: !becomeLog)
  ))
val () = Actor.tell a Ping
val () = Actor.tell a Ping
val () = Actor.tell a Ping
val () = Actor.run ()
val () = print ("become log = ["
                ^ String.concatWith "," (List.rev (!becomeLog)) ^ "]\n")

(* --- supervise: exception is swallowed, actor keeps running --- *)
val supLog = ref ([] : int list)
val sup = Actor.supervise (fn self => fn k =>
  if k = 0 then raise Fail "bad input" else supLog := k :: !supLog)
val () = Actor.tell sup 0
val () = Actor.tell sup 5
val () = Actor.run ()
val () = print ("supervise log = ["
                ^ String.concatWith "," (List.map Int.toString (List.rev (!supLog)))
                ^ "]\n")
val () = print ("supervise alive = " ^ Bool.toString (Actor.isAlive sup) ^ "\n")

(* --- low-level mailbox API: FIFO send/recv --- *)
val ch : int Actor.mailbox = Actor.mailbox ()
val () = Actor.send ch 1
val () = Actor.send ch 2
val () = Actor.send ch 3
val () = print ("mailbox recv = ["
                ^ Int.toString (Actor.recv ch) ^ ","
                ^ Int.toString (Actor.recv ch) ^ ","
                ^ Int.toString (Actor.recv ch) ^ "]\n")
