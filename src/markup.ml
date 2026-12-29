open Printf
module ColorOps = Color
open Preferences

let color_of_kind = function
  | "Value" -> Preferences.editor_tag_color "define"
  | "Type" -> Preferences.editor_tag_color "uident"
  | "Module" -> Preferences.editor_tag_color "uident"
  | "Constructor" -> Preferences.editor_tag_color "uident"
  | "Variant" -> Preferences.editor_tag_color "uident"
  | "Label" -> Preferences.editor_tag_color "uident"
  | "Class" -> Preferences.editor_tag_color "structure"
  | "Inherit" -> Preferences.editor_tag_color "structure"
  | "ClassLets" -> ?? Oe_config.warning_underline_color |> GDraw.color
  | "Initializer" -> Preferences.editor_tag_color "structure"
  | "Method" -> Preferences.editor_tag_color "structure"
  | "ClassType" -> Preferences.editor_tag_color "structure"
  | "Signature" -> Preferences.editor_tag_color "uident"
  | "Exn" -> `NAME "red" |> GDraw.color
  | "Ref" -> Preferences.editor_tag_color "infix"
  | "#" -> Preferences.editor_tag_color "lident"
  | x -> Preferences.editor_tag_color "lident"

let span ?(extra="") ?(text="") color glyph =
  Printf.sprintf "<span font_family='OCamlEditor' color='%s'%s>%s</span>%s" color extra glyph text

let icon_of_kind kind =
  let color = kind |> color_of_kind |> ColorOps.name_of_gdk in
  match kind with
  | "Value"       -> span color ""
  | "Ref"         -> span color ~extra:" weight='600'" ""
  | "Type"        -> span color "\u{1D495}"
  | "Module"      -> span color "󰆦"
  | "Signature"   -> span color "󰆧"
  | "Constructor" -> span color ~extra:" size='smaller'" ""
  | "Label"       -> span color ~extra:" size='smaller'" "󰫍"
  | "Class"       -> span color ~extra:" size='larger'" ""
  | "ClassType"   -> span color ~extra:" size='larger' alpha='60%'" ""
  | "Method"      -> span color ""
  | "Inherit"     -> span color ~extra:" weight='600'" "󰁃"
  | "Initializer" -> span color ~text:"\u{2000}<i>initializer</i>" "󰰄"
  | "Exn"         -> span color ~extra:" style='italic'" ""
  | "ClassLets"   -> span color ~text:"<i>let bindings</i>" ""
  | "#"           -> span color "#"
  | x           -> span color x

(** Icon of an outline node: its flavor, when there is one, refines the kind. *)
let icon_of_node { Merlin_t.ol_kind; ol_flavor; _ } =
  let color () = ol_kind |> color_of_kind |> ColorOps.name_of_gdk in
  let glyph ?extra glyph = span ?extra (color ()) glyph in
  let faded = " alpha='50%'" in
  let priv = sprintf
      "%s<sub><span color='%s'>\u{2005}%s</span></sub>"
      Icon_set.outline_method
      (Preferences.editor_tag_color "lident" |> ColorOps.name_of_gdk)
      Icon_set.outline_private
  in
  match ol_flavor with
  | Merlin_t.Default  -> icon_of_kind ol_kind
  | Record            -> glyph Icon_set.outline_record
  | Variant           -> glyph Icon_set.outline_variant
  | Alias             -> glyph Icon_set.outline_alias
  | Abstract          -> glyph Icon_set.outline_abstract
  | Function          -> glyph Icon_set.outline_function
  | Private           -> glyph priv
  | Private_virtual   -> glyph ~extra:faded priv
  | Virtual           -> glyph ~extra:faded Icon_set.outline_method

let type_info ?(color=Oe_config.colored_types) ?link text =
  if color || link <> None then
    Lexical_markup.parse ~use_bold:false ~use_color:color ?link Preferences.preferences#get ?highlights:None text
    |> Print_type.replace_simbols_in_markup
  else Print_type.markup2 text

class odoc () =
  let code_color = ?? (preferences#get.Settings_j.editor_fg_color_popup) in
  let code_font_size =
    let font = preferences#get.Settings_j.editor_completion_font in
    Str.string_after font (String.rindex font ' ' + 1)
  in
  let code_font_name = Preferences.preferences#get.Settings_j.editor_base_font in
  let code_font_family =
    String.sub code_font_name 0 (Option.value (String.rindex_opt code_font_name ' ') ~default:(String.length code_font_name)) in
  let code_span text =
    text
    |> Glib.Markup.escape_text
    |> sprintf "<span color='%s' font='%s %s'>%s</span>" code_color code_font_family code_font_size
  in
  object (self)
    method code_font_family = code_font_family
    method code_font_size = code_font_size

    (** Render an ocamldoc comment body as Pango markup.

        [parse_comment] recovers from invalid syntax instead of raising, which is
        what we want for a completion popup: a malformed comment degrades rather
        than losing the whole tooltip. Its warnings are therefore ignored, and
        the location we pass is a placeholder, since the text reaches us already
        extracted and there is no file to point back to. *)
    method convert info =
      let location = { Lexing.pos_fname = ""; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 } in
      Odoc_parser.parse_comment ~location ~text:info
      |> Odoc_parser.ast
      |> List.filter_map begin fun element ->
        match Odoc_parser.Loc.value element with
        (* @param, @return and friends were kept apart from the description by
           Odoc_info and never rendered here; keep leaving them out. *)
        | `Tag _ -> None
        | `Heading (_, _, text) ->
            Some (sprintf "<span weight='bold'>%s</span>" (self#inlines text))
        | #Odoc_parser.Ast.nestable_block_element as block ->
            Some (self#block (Odoc_parser.Loc.same element block))
      end
      |> String.concat "\n"

    method private blocks blocks =
      blocks |> List.map self#block |> String.concat "\n"

    method private block block =
      let span = Odoc_parser.Loc.location block in
      match Odoc_parser.Loc.value block with
      | `Paragraph text -> self#inlines text
      | `Code_block { Odoc_parser.Ast.content; _ } ->
          (* The AST holds the raw text between the delimiters; codeblock_content
             applies odoc's de-indentation rules. *)
          let code, _ = Odoc_parser.codeblock_content span (Odoc_parser.Loc.value content) in
          code
          |> Glib.Markup.escape_text
          |> sprintf "\n<span color='%s' font='%s %s'>%s</span>\n" code_color code_font_family code_font_size
      | `Verbatim text ->
          let text, _ = Odoc_parser.verbatim_content span text in
          text
          |> Glib.Markup.escape_text
          |> sprintf "<tt>%s</tt>"
      | `List (`Unordered, _, items) ->
          items
          |> List.map self#blocks
          |> String.concat "\n\u{2022}  "
          |> sprintf "\n\u{2022}  %s\n"
      | `List (`Ordered, _, items) ->
          "\n" ^
          (items
           |> List.map self#blocks
           |> List.mapi (fun i -> sprintf "%3d)  %s" (i + 1))
           |> String.concat "\n")
      | `Math_block text -> sprintf "<tt>%s</tt>" (Glib.Markup.escape_text text)
      (* Nothing sensible to show in a one-paragraph popup. *)
      | `Modules _ | `Table _ | `Media _ -> ""

    method private inlines text =
      text
      |> List.map (fun element -> self#inline (Odoc_parser.Loc.value element))
      |> String.concat ""

    method private inline = function
      | `Word word -> Glib.Markup.escape_text word
      | `Space _ -> " "
      | `Code_span code -> code_span code
      (* Markup aimed at another backend (HTML, LaTeX): show it as plain text. *)
      | `Raw_markup (_, text) -> Glib.Markup.escape_text text
      | `Math_span text -> sprintf "<tt>%s</tt>" (Glib.Markup.escape_text text)
      | `Styled (style, text) ->
          let text = self#inlines text in
          begin
            match style with
            | `Bold -> sprintf "<b>%s</b>" text
            | `Italic | `Emphasis -> sprintf "<i>%s</i>" text
            | `Superscript -> sprintf "<sup>%s</sup>" text
            | `Subscript -> sprintf "<sub>%s</sub>" text
          end
      | `Reference (_, target, text) ->
          sprintf "%s%s" (code_span (Odoc_parser.Loc.value target)) (self#inlines text)
      | `Link (url, text) ->
          sprintf "%s (<tt>%s</tt>)" (self#inlines text) (Glib.Markup.escape_text url)
  end
