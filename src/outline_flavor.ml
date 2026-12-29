(** Finer classification of outline nodes, used to choose their icon.

    All functions are pure: no global state (unlike [Lexer]), so they can run in
    the thread that queries Merlin, on the same source snapshot. *)

open Merlin_t

type token = { text : string; offset : int }

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '\128' .. '\255' -> true
  | _ -> false

let is_operator_char = function
  | '!' | '$' | '%' | '&' | '*' | '+' | '-' | '.' | '/' | ':' | '=' | '?'
  | '@' | '^' | '|' | '~' | '#' | ',' | ';' -> true
  | _ -> false

let is_quote_id_char = function 'a' .. 'z' | '_' -> true | _ -> false

(** Splits OCaml source into tokens, dropping comments and literals. Only the
    distinctions needed here are made: ["->"], ["<"] and [">"] are always
    separate tokens, and ["[<"], ["[>"] count as a single ["["]. *)
let tokenize source =
  let len = String.length source in
  let char_at i = if i < len then source.[i] else '\000' in
  let rec skip_while pred i = if i < len && pred source.[i] then skip_while pred (i + 1) else i in
  (* The following functions return the offset just after what they skip. *)
  let rec skip_string i =
    if i >= len then len
    else match source.[i] with
      | '"' -> i + 1
      | '\\' -> skip_string (i + 2)
      | _ -> skip_string (i + 1)
  in
  (* [{id|...|id}], with [i] on the opening brace. *)
  let quoted_string i =
    let bar = skip_while is_quote_id_char (i + 1) in
    if char_at bar <> '|' then None
    else
      let closing = "|" ^ String.sub source (i + 1) (bar - i - 1) ^ "}" in
      let size = String.length closing in
      let rec matches j k = k = size || (char_at (j + k) = closing.[k] && matches j (k + 1)) in
      let rec find j =
        if j >= len then len else if matches j 0 then j + size else find (j + 1)
      in
      Some (find (bar + 1))
  in
  (* A quote may start a char literal or a type variable. *)
  let skip_quote i =
    if char_at (i + 1) = '\\' then
      match String.index_from_opt source (min len (i + 3)) '\'' with
      | Some j -> j + 1
      | None -> len
    else if char_at (i + 2) = '\'' then i + 3
    else i + 1
  in
  let rec skip_comment depth i =
    if i >= len then len
    else match source.[i], char_at (i + 1) with
      | '*', ')' -> if depth = 1 then i + 2 else skip_comment (depth - 1) (i + 2)
      | '(', '*' -> skip_comment (depth + 1) (i + 2)
      | '"', _ -> skip_comment depth (skip_string (i + 1))
      | '\'', _ -> skip_comment depth (skip_quote i)
      | '{', _ ->
          skip_comment depth (match quoted_string i with Some j -> j | None -> i + 1)
      | c, _ when is_ident_char c -> skip_comment depth (skip_while is_ident_char i)
      | _ -> skip_comment depth (i + 1)
  in
  let rec operator_end i =
    if is_operator_char (char_at i) && not (char_at i = '-' && char_at (i + 1) = '>')
    then operator_end (i + 1)
    else i
  in
  let rec scan acc i =
    let emit text next = scan ({ text; offset = i } :: acc) next in
    let word next = emit (String.sub source i (next - i)) next in
    if i >= len then List.rev acc
    else match source.[i], char_at (i + 1) with
      | (' ' | '\t' | '\r' | '\n'), _ -> scan acc (i + 1)
      | '(', '*' -> scan acc (skip_comment 1 (i + 2))
      | '"', _ -> scan acc (skip_string (i + 1))
      | '\'', _ -> scan acc (skip_quote i)
      | '{', _ ->
          begin match quoted_string i with
          | Some next -> scan acc next
          | None -> emit "{" (i + 1)
          end
      | '[', ('<' | '>') -> emit "[" (i + 2)
      | '-', '>' -> emit "->" (i + 2)
      | c, _ when is_ident_char c -> word (skip_while is_ident_char i)
      | c, _ when is_operator_char c -> word (operator_end i)
      | _ -> word (i + 1)
  in
  Array.of_list (scan [] 0)

(** Index of the first token at or after [offset] (binary search). *)
let first_token_from tokens offset =
  let rec search low high =
    if low >= high then low
    else
      let mid = (low + high) / 2 in
      if tokens.(mid).offset < offset then search (mid + 1) high
      else search low mid
  in
  search 0 (Array.length tokens)

(** First token in [[first, last)], outside any bracket, satisfying [pred]. *)
let find_at_top_level tokens ~first ~last pred =
  let rec find depth i =
    if i >= last then None
    else match tokens.(i).text with
      | "(" | "[" | "{" | "<" -> find (depth + 1) (i + 1)
      | ")" | "]" | "}" | ">" -> find (depth - 1) (i + 1)
      | text when depth = 0 && pred text -> Some i
      | _ -> find depth (i + 1)
  in
  find 0 first

(** A value is a function if its type, as printed by Merlin, has an arrow
    outside any bracket. *)
let value_flavor = function
  | None -> Default
  | Some typ ->
      let tokens = tokenize typ in
      find_at_top_level tokens ~first:0 ~last:(Array.length tokens) (String.equal "->")
      |> Option.fold ~none:Default ~some:(fun _ -> Function)

(** Flavor of a type declaration that is neither a record nor a variant, or of an
    extension, from the tokens in [[first, last)]. *)
let type_flavor tokens ~first ~last ~has_constructors =
  let text i = if i < last then tokens.(i).text else "" in
  let header =
    find_at_top_level tokens ~first ~last
      (function "=" | "+=" | "constraint" -> true | _ -> false)
  in
  (* Depending on the node, Merlin's range of an extension [type t += C] may
     start at the constructor instead of at [type]. *)
  let starts_at_constructor =
    match text first with
    | "" -> false
    | "|" -> true
    | word -> 'A' <= word.[0] && word.[0] <= 'Z'
  in
  let is_extension =
    starts_at_constructor || Option.fold ~none:false ~some:(fun i -> text i = "+=") header
  in
  if is_extension then Default
  else if has_constructors then Variant
  else
    match header with
    | Some i when text i = "=" ->
        let manifest = if text (i + 1) = "private" then i + 2 else i + 1 in
        if text manifest = ".." then Default else Alias
    | _ -> Abstract

(** Flavor of a method, from the modifiers around the [method] keyword. [anchor]
    is the index of either that keyword or the method name. *)
let method_flavor tokens anchor =
  let text i = if i >= 0 && i < Array.length tokens then tokens.(i).text else "" in
  let rec modifiers step i ~private_ ~virtual_ =
    match text i with
    | "private" -> modifiers step (i + step) ~private_:true ~virtual_
    | "virtual" -> modifiers step (i + step) ~private_ ~virtual_:true
    | "!" | "mutable" -> modifiers step (i + step) ~private_ ~virtual_
    | _ ->
        match private_, virtual_ with
        | true, true -> Private_virtual
        | true, false -> Private
        | false, true -> Virtual
        | false, false -> Default
  in
  let step = if text anchor = "method" then 1 else -1 in
  modifiers step (anchor + step) ~private_:false ~virtual_:false

(** [annotate ~source nodes] returns a copy of the outline with [ol_flavor] set.
    Positions of [nodes] must refer to [source]: lines from 1, columns in bytes. *)
let annotate ~source nodes =
  let tokens = tokenize source in
  let line_offsets =
    let rec collect acc i =
      match String.index_from_opt source i '\n' with
      | Some newline -> collect ((newline + 1) :: acc) (newline + 1)
      | None -> Array.of_list (List.rev acc)
    in
    collect [ 0 ] 0
  in
  let token_at { line; col } =
    let line = max 1 (min line (Array.length line_offsets)) in
    first_token_from tokens (line_offsets.(line - 1) + col)
  in
  let has_child kind node = List.exists (fun child -> child.ol_kind = kind) node.ol_children in
  let flavor node =
    match node.ol_kind with
    | "Value" -> value_flavor node.ol_type
    | "Type" when has_child "Label" node -> Record
    | "Type" ->
        type_flavor tokens ~first:(token_at node.ol_start) ~last:(token_at node.ol_stop)
          ~has_constructors:(has_child "Constructor" node)
    | "Method" ->
        let anchor =
          match node.ol_selection with
          | Some selection -> selection.start
          | None -> node.ol_start
        in
        method_flavor tokens (token_at anchor)
    | _ -> Default
  in
  let rec annotate_node node =
    { node with ol_flavor = flavor node; ol_children = List.map annotate_node node.ol_children }
  in
  List.map annotate_node nodes
