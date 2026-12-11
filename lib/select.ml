(* Denne fil bruges til at vælge mellem flere operationer på mine channels.
   List.exists er en indbygget funktion i OCaml som gennemgår en liste
   og stopper så snart en operation returnerer true. På den måde slipper
   jeg for selv at gennemgå listen med rekursion. Hvis ingen af mine
   operationer er klar, udføres default i stedet. Hjælp fra AI *)

let select operations default =
  if not (List.exists (fun operation -> operation ()) operations) then
    default ()