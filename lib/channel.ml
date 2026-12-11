
(* Definition af min channel og de data den skal indeholde *)
type 'a channel_definition = {
  mutable value : 'a option;
  mutable received_count : int;
  mutable sending : bool;
  mutable closed : bool;
  capacity : int;
  zero_value : 'a;
  buffer : 'a Queue.t;
  waiting_receivers : 'a option ref Queue.t;
  mutex : Mutex.t;
  condition : Condition.t
}


(* Funktion der opretter en ny tom channel.
   Capacity bestemmer om det er en buffered eller unbuffered channel *)
let new_channel capacity zero_value = {
  value = None;
  received_count = 0;
  sending = false;
  closed = false;
  capacity = capacity;
  zero_value = zero_value;
  buffer = Queue.create ();
  waiting_receivers = Queue.create ();
  mutex = Mutex.create ();
  condition = Condition.create ()
}


(* Funktion der sender en besked gennem min unbuffered channel.
   Senderen skal vente til beskeden er modtaget *)
let send_unbuffered channel message =
  Mutex.lock channel.mutex;

  (* Venter hvis en anden sender er i gang *)
  while channel.sending && not channel.closed do
    Condition.wait channel.condition channel.mutex
  done;

  (* Tjekker om vores channel er lukket *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    failwith "Channel er lukket"
  );

  (* Hvis der allerede er en modtager klar, gives beskeden direkte til den *)
  if not (Queue.is_empty channel.waiting_receivers) then (
    let receiver = Queue.take channel.waiting_receivers in
    receiver := Some message;
    Condition.broadcast channel.condition;
    Mutex.unlock channel.mutex
  ) else (

    (* Reserverer channel til denne sender og gemmer den nuværende tæller *)
    channel.sending <- true;
    let previous_count = channel.received_count in

    (* Gemmer beskeden midlertidigt og vækker de threads der venter *)
    channel.value <- Some message;
    Condition.broadcast channel.condition;

    (* Venter til tælleren ændrer sig eller vores channel bliver lukket *)
    while channel.received_count = previous_count
          && not channel.closed do
      Condition.wait channel.condition channel.mutex
    done;

    (* Hvis tælleren ikke har ændret sig, er beskeden ikke blevet modtaget *)
    if channel.received_count = previous_count then (
      channel.value <- None;
      channel.sending <- false;
      Condition.broadcast channel.condition;
      Mutex.unlock channel.mutex;
      failwith "Channel er lukket"
    );

    (* Gør channel klar til næste sender *)
    channel.sending <- false;
    Condition.broadcast channel.condition;

    Mutex.unlock channel.mutex
  )


(* Funktion der forsøger at sende en besked gennem min unbuffered channel.
   Returnerer false hvis der ikke allerede er en modtager klar *)
let try_send_unbuffered channel message =
  Mutex.lock channel.mutex;

  (* Tjekker om channel er lukket *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    failwith "Channel er lukket"
  );

  (* Hvis der ikke er nogen ventende modtagere returneres false *)
  if Queue.is_empty channel.waiting_receivers then (
    Mutex.unlock channel.mutex;
    false
  ) else (
    (* Henter den første ventende modtager og giver den beskeden *)
    let receiver = Queue.take channel.waiting_receivers in
    receiver := Some message;
    Condition.broadcast channel.condition;

    Mutex.unlock channel.mutex;
    true
  )


(* Funktion der sender en besked til min buffer.
   Hvis min buffer er fuld skal senderen vente på at der bliver plads *)
let send_buffered channel message =
  Mutex.lock channel.mutex;

  (* Venter hvis buffer er fuld *)
  while Queue.length channel.buffer >= channel.capacity
        && not channel.closed do
    Condition.wait channel.condition channel.mutex
  done;

  (* Tjekker om channel er lukket *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    failwith "Channel er lukket"
  );

  (* Tilføjer beskeden til buffer og vækker de threads der venter *)
  Queue.add message channel.buffer;
  Condition.broadcast channel.condition;

  Mutex.unlock channel.mutex


(* Funktion der forsøger at sende en besked til min buffer.
   Returnerer false hvis min buffer er fuld i stedet for at vente *)
let try_send_buffered channel message =
  Mutex.lock channel.mutex;

  (* Tjekker om channel er lukket *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    failwith "Channel er lukket"
  );

  (* Tjekker om min buffer er fuld *)
  if Queue.length channel.buffer >= channel.capacity then (
    Mutex.unlock channel.mutex;
    false
  ) else (
    (* Hvis der er plads tilføjes beskeden og der returneres true *)
    Queue.add message channel.buffer;
    Condition.broadcast channel.condition;

    Mutex.unlock channel.mutex;
    true
  )


(* Fælles funktion til at sende en besked.
   Tjekker capacity for at finde ud af hvilken send funktion der skal bruges *)
let send channel message =
  if channel.capacity = 0 then
    send_unbuffered channel message
  else
    send_buffered channel message


(* Funktion der modtager en besked fra min unbuffered channel.
   Hvis der ikke er en besked klar skal modtageren vente *)
let receive_unbuffered channel =
  Mutex.lock channel.mutex;

  (* Hvis channel er lukket returneres min zero_value *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    channel.zero_value
  ) else (
    match channel.value with
    | Some message ->

        (* Der ligger allerede en besked klar fra en sender.
           Tømmer value og opdaterer tælleren *)
        channel.value <- None;
        channel.received_count <- channel.received_count + 1;

        (* Vækker blandt andet senderen så den kan fortsætte *)
        Condition.broadcast channel.condition;

        Mutex.unlock channel.mutex;
        message

    | None ->
        (* Hvis der ikke er en besked klar opretter jeg en reference
           og tilføjer mig selv som ventende modtager *)
        let receiver = ref None in
        Queue.add receiver channel.waiting_receivers;

        (* Venter til jeg modtager en besked eller channel lukkes *)
        while Option.is_none !receiver && not channel.closed do
          Condition.wait channel.condition channel.mutex
        done;

        (* Tjekker om jeg har modtaget en besked.
           Ellers returneres min zero_value *)
        let message =
          match !receiver with
          | Some message -> message
          | None -> channel.zero_value
        in

        Mutex.unlock channel.mutex;
        message
  )


(* Funktion der forsøger at modtage en besked fra min unbuffered channel.
   Returnerer None hvis der ikke er en besked klar *)
let try_receive_unbuffered channel =
  Mutex.lock channel.mutex;

  (* Tjekker om min channel er lukket *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    Some channel.zero_value
  ) else (
    match channel.value with
    | None ->
        (* Der er ingen besked klar så vi returnerer None *)
        Mutex.unlock channel.mutex;
        None

    | Some message ->
        (* Tømmer value og opdaterer tælleren *)
        channel.value <- None;
        channel.received_count <- channel.received_count + 1;

        (* Vækker de ventende threads så senderen kan fortsætte *)
        Condition.broadcast channel.condition;

        Mutex.unlock channel.mutex;
        Some message
  )


(* Funktion der modtager en besked fra min buffer.
   Hvis min buffer er tom skal modtageren vente *)
let receive_buffered channel =
  Mutex.lock channel.mutex;

  (* Venter hvis min buffer er tom og channel stadig er åben *)
  while Queue.is_empty channel.buffer && not channel.closed do
    Condition.wait channel.condition channel.mutex
  done;

  (* Returnerer zero_value hvis min buffer er tom og channel er lukket *)
  if Queue.is_empty channel.buffer && channel.closed then (
    Mutex.unlock channel.mutex;
    channel.zero_value
  ) else (
    (* Henter og fjerner den første besked fra min buffer *)
    let message = Queue.take channel.buffer in
    Condition.broadcast channel.condition;

    Mutex.unlock channel.mutex;
    message
  )


(* Funktion der forsøger at modtage en besked fra min buffer.
   Returnerer None hvis min buffer er tom og channel stadig er åben *)
let try_receive_buffered channel =
  Mutex.lock channel.mutex;

  (* Tjekker om min buffer er tom *)
  if Queue.is_empty channel.buffer then (
    if channel.closed then (
      (* Hvis channel også er lukket returneres zero_value *)
      Mutex.unlock channel.mutex;
      Some channel.zero_value
    ) else (
      Mutex.unlock channel.mutex;
      None
    )
  ) else (
    (* Henter og fjerner den første besked fra min buffer *)
    let message = Queue.take channel.buffer in
    Condition.broadcast channel.condition;

    Mutex.unlock channel.mutex;
    Some message
  )


(* Fælles funktion til at modtage en besked.
   Tjekker capacity for at finde ud af hvilken receive funktion der skal bruges *)
let receive channel =
  if channel.capacity = 0 then
    receive_unbuffered channel
  else
    receive_buffered channel


(* Funktion der lukker min channel og vækker de threads der stadig venter *)
let close channel =
  Mutex.lock channel.mutex;

  (* Det skal ikke være muligt at lukke den samme channel to gange *)
  if channel.closed then (
    Mutex.unlock channel.mutex;
    failwith "Channel er allerede lukket"
  );

  channel.closed <- true;

  (* Hvis det er en unbuffered channel fjernes en eventuel besked
     der ikke er modtaget endnu og køen med ventende modtagere *)
  if channel.capacity = 0 then (
    channel.value <- None;
    Queue.clear channel.waiting_receivers
  );

  (* Vækker alle ventende threads så de kan opdage at channel er lukket *)
  Condition.broadcast channel.condition;

  Mutex.unlock channel.mutex


(* Fælles funktion der forsøger at sende en besked uden at vente på
   en modtager eller plads i buffer. Tjekker hvilken type channel vi har *)
let try_send channel message =
  if channel.capacity = 0 then
    try_send_unbuffered channel message
  else
    try_send_buffered channel message


(* Fælles funktion der forsøger at modtage en besked uden at vente på
   en besked. Tjekker hvilken type channel vi har *)
let try_receive channel =
  if channel.capacity = 0 then
    try_receive_unbuffered channel
  else
    try_receive_buffered channel