type index = (int, int list) Hashtbl.t

type builder = (int, int list) Hashtbl.t

let encode s i =
  (Char.code s.[i] lsl 16)
  lor (Char.code s.[i + 1] lsl 8)
  lor Char.code s.[i + 2]

let create_builder ?(size = 65536) () = Hashtbl.create size

let add (builder : builder) doc_id s =
  let len = String.length s in
  (* Avoid duplicates of the same document *)
  let seen = Hashtbl.create len in
  for i = 0 to len - 3 do
    let key = encode s i in
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      let docs =
        match Hashtbl.find_opt builder key with
        | None -> []
        | Some docs -> docs
      in
      Hashtbl.replace builder key (doc_id :: docs)
    end
  done

let finish (builder : builder) =
  let index = Hashtbl.create (Hashtbl.length builder) in
  Hashtbl.iter
    (fun key docs -> Hashtbl.add index key (List.rev docs))
    builder;
  Hashtbl.reset builder;
  (index : index)

let find (index : index) trigram =
  if String.length trigram <> 3 then invalid_arg __FUNCTION__;
  let key = encode trigram 0 in
  match Hashtbl.find_opt index key with
  | None -> []
  | Some docs -> docs
