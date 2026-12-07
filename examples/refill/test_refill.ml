open Crowbar

(* The second draw refills the 256-byte buffer while 128 bytes of the first
   refill are still unread. *)
let () =
  add_test ~name:"refill" [bytes_fixed 128; bytes_fixed 129] @@ fun a b ->
  check (String.length a = 128 && String.length b = 129)
