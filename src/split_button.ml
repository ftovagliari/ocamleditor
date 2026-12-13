type menu_entry =
  | Item of string * (unit -> unit)
  | Separator

let (!!) w = w#coerce

(** Adds multiple CSS classes to a widget. *)
let (<==) (widget : GObj.widget) cls = List.iter widget#misc#style_context#add_class cls

(** Adds a CSS class to a list of widgets. *)
let (<--) (widgets : GObj.widget list) cls = List.iter (fun w -> w#misc#style_context#add_class cls) widgets

(** Removes a CSS class to a list of widgets. *)
let (-->) (widgets : GObj.widget list) cls = List.iter (fun w -> w#misc#style_context#remove_class cls) widgets

let glyph_arrow = "\u{eab4}"
let glyph_arrow_menu_only = "\u{eb6e}"

class split_button ~(label:GMisc.label) ?(entries=[]) ?(menu_only=false) ?packing () =
  let clicked = new clicked () in
  let popup = new popup () in
  let box = GPack.hbox ~spacing:0 ?packing () in
  let button_action = GButton.button ~packing:(box#pack ~expand:true ~fill:false) () in
  let button_arrow = GButton.toggle_button ~packing:(box#pack ~expand:false ~fill:false) ~show:true () in
  let label_arrow = GMisc.label ~text:glyph_arrow () in
  let label_arrow_menu_only = GMisc.label ~text:glyph_arrow_menu_only () in
  let _ = button_arrow#add label_arrow#coerce in
  let button_menu_only = GButton.button ~packing:(box#pack ~expand:true ~fill:false) ~show:false () in
  let box_menu_only = GPack.hbox ~spacing:0 ~packing:button_menu_only#add () in
  let popover = GBin.popover ~relative_to:button_arrow#coerce () in
  let menu = GPack.vbox ~spacing:0 ~packing:popover#add () in
  object (self)
    inherit GObj.widget box#as_widget
    val mutable is_menu_only = false
    val mutable entries = entries

    method popover = popover
    method label = label

    method private set_is_menu_only value =
      is_menu_only <- value;
      if is_menu_only then begin
        [!!box] --> "linked";
        button_action#set_sensitive false;
        button_action#misc#hide();
        button_arrow#misc#hide();
        (*button_action#remove label#coerce;*)
        box_menu_only#add label#coerce;
        box_menu_only#pack ~expand:false ~fill:false !!label_arrow_menu_only;
        button_menu_only#set_sensitive true;
        button_menu_only#set_can_focus false;
        button_menu_only#misc#show();
        popover#set_relative_to button_menu_only#coerce;
      end else begin
        [!!box] <-- "linked";
        button_action#set_sensitive true;
        button_action#misc#show();
        button_arrow#misc#show();
        button_menu_only#misc#hide();
        label#misc#unparent ();
        button_action#add label#coerce;
        popover#set_relative_to button_arrow#coerce;
      end

    initializer
      (*popover#misc#style_context#add_class "no-arrow";*) (* must adjust pointing_to *)
      !!menu <== ["split-button"; "menu"];
      !!button_action <== ["split-button"; "left"];
      !!button_arrow <== ["split-button"; "right"];
      !!label_arrow_menu_only <== ["split-button"; "menu-only"; "right"];
      (*button_arrow#set_sensitive (entries <> []);*)
      button_action#set_can_focus false;
      button_arrow#set_can_focus false;
      self#misc#connect#after#state_changed ~callback:begin fun _ ->
        label_arrow#misc#modify_fg [`NORMAL, `COLOR (label#misc#style#fg `NORMAL)];
        label_arrow#misc#modify_fg [`INSENSITIVE, `COLOR (label#misc#style#fg `INSENSITIVE)];
        button_arrow#misc#set_sensitive self#misc#sensitive;
      end |> ignore;
      button_menu_only#misc#connect#state_changed ~callback:begin fun _ ->
        label_arrow_menu_only#misc#modify_fg [`NORMAL, `COLOR (label#misc#style#fg `NORMAL)];
        label_arrow_menu_only#misc#modify_fg [`INSENSITIVE, `COLOR (label#misc#style#fg `INSENSITIVE)];
        button_arrow#misc#set_sensitive self#misc#sensitive;
      end |> ignore;
      self#misc#connect#after#map ~callback:begin fun _ ->
        if is_menu_only then begin
          button_action#misc#hide();
          button_arrow#misc#hide();
        end else begin
          button_menu_only#misc#hide();
        end
      end |> ignore;

      (* Button action *)
      button_action#connect#clicked ~callback:clicked#call |> ignore;

      (* Events that show the popup. *)
      button_arrow#connect#after#toggled ~callback:begin fun ev ->
        if button_arrow#active then self#popup ();
      end |> ignore;
      button_menu_only#connect#clicked ~callback:self#popup |> ignore;

      popover#connect#closed ~callback:begin fun () ->
        button_arrow#set_active false;
        Gmisclib.Idle.add (fun () -> [!!button_action; !!button_arrow] --> "pressed");
        Gmisclib.Timeout.add_once "" ~ms:500
          ~callback:(fun () -> menu#children |> List.iter (fun c -> c#destroy())) |> ignore;
        entries <- [];
      end |> ignore;

      self#mirror_hover ();
      self#set_is_menu_only menu_only

    method private mirror_hover () =
      button_action#event#connect#enter_notify ~callback:begin fun _ ->
        [!!button_arrow] <-- "hover";
        false
      end |> ignore;
      button_action#event#connect#leave_notify ~callback:begin fun _ ->
        [!!button_arrow] --> "hover";
        false
      end |> ignore;
      button_arrow#event#connect#enter_notify ~callback:begin fun _ ->
        [!!button_action] <-- "hover";
        false
      end |> ignore;
      button_arrow#event#connect#leave_notify ~callback:begin fun _ ->
        [!!button_action] --> "hover";
        false
      end |> ignore;

    method private popup () =
      popup#call ();
      entries
      |> List.rev
      |> self#normalize_entries
      |> List.iter self#add_menu_item;
      Gmisclib.Idle.add (fun () -> [!!button_action; !!button_arrow] <-- "pressed");
      popover#popup()

    method add_entry entry =
      entries <- entry :: entries;
      button_arrow#set_sensitive (entries <> []);

    method private add_menu_item entry =
      match entry with
      | Separator ->
          let sep = GMisc.separator `VERTICAL ~packing:menu#add () in
          sep#misc#show ();
      | Item (markup, cb) ->
          let mi = GButton.button ~relief:`NONE ~packing:menu#add () in
          let label = GMisc.label ~xalign:0. ~packing:mi#add () in
          let callback () =
            cb();
            Gmisclib.Timeout.add_once "" ~ms:200 ~callback:popover#popdown  |> ignore;
          in
          label#set_use_markup true;
          label#set_label markup;
          mi#set_can_focus false;
          !!mi <== ["split-button"; "menu-item"];
          mi#connect#clicked ~callback |> ignore;
          mi#misc#show ();

    method private normalize_entries x =
      match [@warning "-4"] x with
      | (Item _ as i0) :: Separator :: [] -> [i0]
      | ((Item _) as i0) :: ((Item _) as i1) :: rest -> i0 :: Separator :: i1 :: rest
      | _ -> x;

    method connect = new signals ~clicked ~popup

  end

and clicked () = object inherit [unit] GUtil.signal () end
and popup () = object inherit [unit] GUtil.signal () end

and signals ~clicked ~popup =
  object
    inherit GUtil.ml_signals [clicked#disconnect; popup#disconnect ]
    method clicked = clicked#connect ~after
    method popup = popup#connect ~after
  end

let button = new split_button

class tool_button ~label ?menu_only ?homogeneous ?entries ?packing () =
  let tool_item = GButton.tool_item ?homogeneous ?packing () in
  object (self)
    inherit split_button ~label ?menu_only ?entries ~packing:tool_item#add ()

    method as_tool_item = tool_item
    method as_button = (self :> split_button)
  end

let tool_button = new tool_button
