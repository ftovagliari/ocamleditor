open Printf

module Log = Common.Log.Make(struct let prefix = "OCP-INDEX" end)
let _ =
  Log.set_print_timestamp true;
  Log.set_verbosity `ERROR

let (//) = Filename.concat
let [@inline] (!!) none some = Option.fold ~none ~some
let (~~) opt f = f opt
let program = "ocp-index"

type context = string * int option * int option

type location = {
  filename : string;
  line : int;
  column : int;
}

let execute_async command ?(format="") ?(context:context option) ~full_open ident =
  let context =
    context |> !! "" (fun (fn, line, col) ->
        line |> !! (sprintf "%s" fn) (fun ln ->
            col |> !! (sprintf "%s:%d" fn ln) (sprintf "%s:%d,%d" fn ln)))
  in
  let context = if context = "" then "" else "--context=" ^ context in
  let full_open = match full_open with [] -> "" | _ -> String.concat "," full_open |> sprintf "-F %s" in
  let build = "--build=." in
  let i_dirs = "-I ." in
  let arguments = [| command; context; full_open; build; i_dirs; Filename.quote ident; format |] in
  let cmd_line = String.concat " " (program :: (arguments |> Array.to_list)) in
  let channels = Unix.open_process_full cmd_line (Unix.environment ()) in
  Async.create ~name:(sprintf "`%s`" cmd_line) (fun () -> channels)

let fullname_async ~context ident =
  execute_async "print" ~format:"%p" ~context ~full_open:[] ident
  |> Async.map ~name:__FUNCTION__ begin fun ((ic, _, _) as channels) ->
    let pid = Unix.process_full_pid channels in
    let first_line =
      try Some (String.trim (input_line ic))
      with End_of_file ->
        (try Unix.close_process_full channels |> ignore;
         with Unix.Unix_error(Unix.ECHILD, _ , _) -> ());
        None
    in
    (try Unix.waitpid [] pid |> ignore with Unix.Unix_error(Unix.ECHILD, _, _) -> ());
    first_line
  end

let parse_location location =
  let re = Str.regexp "\\(.*\\):\\([0-9]+\\):\\([0-9]+\\)$" in
  if Str.string_match re location 0 then begin
    try
      let filename = Str.matched_group 1 location in
      let line = int_of_string (Str.matched_group 2 location) in
      let column = int_of_string (Str.matched_group 3 location) in
      if filename <> "" && line > 0 then Some {filename; line = line - 1; column}
      else None
    with Failure _ -> None
  end else None

let locate_async ?context ident =
  execute_async "print" ~format:"%l" ?context ~full_open:[] ident
  |> Async.map ~name:__FUNCTION__ begin fun ((ic, _, _) as channels) ->
    let pid = Unix.process_full_pid channels in
    let first_line =
      try Some (String.trim (input_line ic))
      with End_of_file ->
        (try Unix.close_process_full channels |> ignore;
         with Unix.Unix_error(Unix.ECHILD, _ , _) -> ());
        None
    in
    (try Unix.waitpid [] pid |> ignore with Unix.Unix_error(Unix.ECHILD, _, _) -> ());
    Option.bind first_line parse_location
  end
