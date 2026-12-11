
open Channels


(* Test af buffered channel *)
let test_buffered () =
  let channel = Channel.new_channel 2 "" in

  Channel.send channel "Besked 1";
  Channel.send channel "Besked 2";

  assert (Channel.receive channel = "Besked 1");
  assert (Channel.receive channel = "Besked 2");

  print_endline "Test 1: Buffered channel - OK"


(* Test af unbuffered channel *)
let test_unbuffered () =
  let channel = Channel.new_channel 0 "" in
  let sender_done = Atomic.make false in

  let sender () =
    Channel.send channel "Hej fra sender";
    Atomic.set sender_done true
  in

  let t1 = Thread.create sender () in

  Thread.delay 0.5;

  (* Tjekker om sender stadig venter *)
  assert (Atomic.get sender_done = false);

  let message = Channel.receive channel in
  assert (message = "Hej fra sender");

  Thread.join t1;

  assert (Atomic.get sender_done = true);

  print_endline "Test 2: Unbuffered channel - OK"


(* Test af buffer efter close *)
let test_close_buffered () =
  let channel = Channel.new_channel 2 "" in

  Channel.send channel "Besked 1";
  Channel.send channel "Besked 2";

  Channel.close channel;

  assert (Channel.receive channel = "Besked 1");
  assert (Channel.receive channel = "Besked 2");
  assert (Channel.receive channel = "");

  print_endline "Test 3: Close buffered channel - OK"


(* Test af close på unbuffered channel *)
let test_close_unbuffered () =
  let channel = Channel.new_channel 0 "" in

  Channel.close channel;

  assert (Channel.receive channel = "");

  print_endline "Test 4: Close unbuffered channel - OK"


(* Test af send efter close *)
let test_send_after_close capacity =
  let channel = Channel.new_channel capacity "" in

  Channel.close channel;

  let error =
    try
      Channel.send channel "Hej";
      false
    with Failure _ -> true
  in

  assert error;

  Printf.printf "Test 5: Send after close, capacity %d - OK\n" capacity


(* Test af dobbelt close *)
let test_double_close () =
  let channel = Channel.new_channel 1 "" in

  Channel.close channel;

  let error =
    try
      Channel.close channel;
      false
    with Failure _ -> true
  in

  assert error;

  print_endline "Test 6: Double close - OK"


(* Test af non-blocking send *)
let test_try_send () =
  let channel = Channel.new_channel 1 "" in

  assert (Channel.try_send channel "Besked 1" = true);
  assert (Channel.try_send channel "Besked 2" = false);

  assert (Channel.receive channel = "Besked 1");

  assert (Channel.try_send channel "Besked 2" = true);

  print_endline "Test 7: Non-blocking send - OK"


(* Test af non-blocking receive *)
let test_try_receive () =
  let channel = Channel.new_channel 1 "" in

  assert (Channel.try_receive channel = None);

  Channel.send channel "Hej";

  assert (Channel.try_receive channel = Some "Hej");
  assert (Channel.try_receive channel = None);

  Channel.close channel;

  assert (Channel.try_receive channel = Some "");

  print_endline "Test 8: Non-blocking receive - OK"


(* Forsøger at modtage fra en channel *)
let receive_operation channel result () =
  match Channel.try_receive channel with
  | Some message ->
      result := message;
      true
  | None -> false


(* Test af select hvor ingen channels er klar *)
let test_select_default () =
  let channel1 = Channel.new_channel 1 "" in
  let channel2 = Channel.new_channel 1 "" in
  let result = ref "" in

  Select.select [
    receive_operation channel1 result;
    receive_operation channel2 result
  ] (fun () -> result := "Default");

  assert (!result = "Default");

  print_endline "Test 9: Select default - OK"


(* Test af select hvor en channel er klar *)
let test_select_one () =
  let channel1 = Channel.new_channel 1 "" in
  let channel2 = Channel.new_channel 1 "" in
  let result = ref "" in

  Channel.send channel2 "Besked 2";

  Select.select [
    receive_operation channel1 result;
    receive_operation channel2 result
  ] (fun () -> result := "Default");

  assert (!result = "Besked 2");

  print_endline "Test 10: Select one ready channel - OK"


(* Test af select hvor begge channels er klar *)
let test_select_multiple () =
  let channel1 = Channel.new_channel 1 "" in
  let channel2 = Channel.new_channel 1 "" in
  let result = ref "" in

  Channel.send channel1 "Besked 1";
  Channel.send channel2 "Besked 2";

  Select.select [
    receive_operation channel1 result;
    receive_operation channel2 result
  ] (fun () -> result := "Default");

  assert (!result = "Besked 1");

  (* Tjekker om besked 2 stadig ligger i channel 2 *)
  assert (Channel.try_receive channel2 = Some "Besked 2");

  print_endline "Test 11: Select multiple ready channels - OK"


(* Test af send med select *)
let test_select_send () =
  let channel = Channel.new_channel 1 "" in

  Select.select [
    (fun () -> Channel.try_send channel "Hej")
  ] (fun () -> assert false);

  assert (Channel.try_receive channel = Some "Hej");

  print_endline "Test 12: Select send - OK"


(* Kører alle mine tests *)
let () =
  test_buffered ();
  test_unbuffered ();
  test_close_buffered ();
  test_close_unbuffered ();
  test_send_after_close 0;
  test_send_after_close 1;
  test_double_close ();
  test_try_send ();
  test_try_receive ();
  test_select_default ();
  test_select_one ();
  test_select_multiple ();
  test_select_send ();

  print_endline "\nAlle tests er bestået"



(* Opretter en Channeol*)
(* let my_channel = Channels.Channel.new_channel 1 ""

(*første threat der der sender en besked*)
let thread_sender1 () =
  Thread.delay 3.0;
  Channels.Channel.send my_channel "Sender 1";
  print_endline "Sender 1 er færdig"

(* Anden thread sender en besked *)
let thread_sender2 () =
  Thread.delay 3.0;
  Channels.Channel.send my_channel "Sender 2";
  print_endline "Sender 2 er færdig"

(* Funktionen som modtager en besked *)
let thread_receiver () =
  print_endline "Modtager venter på beskeder";

  for _ = 1 to 2 do
  let message = Channels.Channel.receive my_channel in
   Printf.printf "Modtaget: %s\n%!" message
  done


  let () =
    let t1 = Thread.create thread_sender1 () in
    let t2 = Thread.create thread_sender2 () in
    let t3 = Thread.create thread_receiver () in

    Thread.join t1;
  Thread.join t2;
  Thread.join t3; *)
