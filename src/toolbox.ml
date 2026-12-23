(*

  OCamlEditor
  Copyright (C) 2010-2014 Francesco Tovagliari

  This file is part of OCamlEditor.

  OCamlEditor is free software: you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation, either version 3 of the License, or
  (at your option) any later version.

  OCamlEditor is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details.

  You should have received a copy of the GNU General Public License
  along with this program. If not, see <http://www.gnu.org/licenses/>.

*)


open Preferences

(** {2 Description of the toolbar} *)

type kind =
  | Button of {
      icon   : string option;  (** Without an icon, the button shows its label. *)
      color  : string option;
      width  : int option;
      action : unit -> unit;
    }
  | Split of {
      icon   : string;
      color  : string option;
      menu   : Split_button.split_button -> unit;  (** Fills the popup. *)
      action : unit -> unit;
    }
  | Separator

type 'a item = {
  id    : int;  (** Saved in the preferences to record which items are visible. *)
  tag   : 'a;
  label : string;
  kind  : kind;
}

let button ?icon ?color ?width id tag label action =
  { id; tag; label; kind = Button { icon; color; width; action } }

let split ~icon ?color ~menu id tag label action =
  { id; tag; label; kind = Split { icon; color; menu; action } }

let separator id =
  { id; tag = `SEP; label = ""; kind = Separator }

(** {2 Actions} *)

let build_with_deps browser target () =
  Task_console.exec ~editor:browser#editor ~with_deps:true `COMPILE target |> ignore

let populate_build_deps_menu browser split_button =
  let add label target =
    split_button#add_entry (Split_button.Item (label, build_with_deps browser target))
  in
  browser#with_current_project begin fun project ->
    browser#with_default_target begin fun target ->
      let label = Printf.sprintf "Build \xC2\xAB%s\xC2\xBB and dependencies" target.Target.name in
      add label target
    end;
    project.Prj.targets |> List.iter (fun tg -> add tg.Target.name tg)
  end

let build_default_target_with_deps browser () =
  browser#with_current_project begin fun _ ->
    browser#with_default_target begin fun target ->
      build_with_deps browser target ()
    end
  end

let toggle_visibility messages () =
  messages#set_visible (not messages#visible)

(** {2 Items, in display order} *)

let specs ~browser =
  let editor : Editor.editor = browser#editor in
  [
    split 30 `BACK "Go Back"
      ~icon:Icon_set.toolbar_back
      ~menu:(browser#create_menu_history `BACK)
      (fun () -> browser#goto_location `PREV);

    split 40 `FORWARD "Go Forward"
      ~icon:Icon_set.toolbar_forward
      ~menu:(browser#create_menu_history `FORWARD)
      (fun () -> browser#goto_location `NEXT);

    button 50 `LAST_EDIT_LOC "Go to Last Edit Location"
      ~icon:Icon_set.toolbar_last_edit_loc
      (fun () -> browser#goto_location `LAST);

    separator 60;

    button 100 `NEW_FILE "New File..."
      ~icon:Icon_set.toolbar_new_file
      (fun () -> browser#dialog_file_new ());

    button 200 `OPEN_FILE "Open File..."
      ~icon:Icon_set.toolbar_open_file
      (fun () -> editor#dialog_file_open ());

    button 300 `SAVE "Save"
      ~icon:Icon_set.toolbar_save ~color:"#1E90FF"
      (fun () -> Gaux.may ~f:editor#save (editor#get_page `ACTIVE));

    split 400 `SAVE_ALL "Save All"
      ~icon:Icon_set.toolbar_save_all ~color:"#1E90FF"
      ~menu:(browser#toolbar#save_all_menu browser)
      (fun () -> browser#save_all ());

    button 500 `CLOSE "Close Current File"
      ~icon:Icon_set.toolbar_close
      (fun () -> editor#with_current_page (fun p -> ignore (editor#dialog_confirm_close p)));

    separator 600;

    button 700 `FIND_REPL "Find in Buffer"
      ~icon:Icon_set.toolbar_find_in_buffer
      (fun () ->
         Menu_search.find_replace ?find_all:None ?search_word_at_cursor:None editor);

    button 800 `FIND_REPL_PATH "Find in Path"
      ~icon:Icon_set.toolbar_find_in_path
      (fun () ->
         Menu_search.find_replace ?find_all:None ?find_in_buffer:(Some false)
           ?search_word_at_cursor:None editor);

    separator 900;

    button 1000 `VIEW_MESSAGES "View Messages"
      ~icon:Icon_set.toolbar_view_messages ~width:70
      (fun () -> toggle_visibility (Messages.vmessages ()) ());

    button 1100 `VIEW_HMESSAGES "View Messages (Right Pane)"
      ~icon:Icon_set.toolbar_view_hmessages
      (fun () -> toggle_visibility (Messages.hmessages ()) ());

    separator 1200;

    button 1300 `EVAL_TOPLEVEL "Eval in Toplevel"
      ~icon:Icon_set.toolbar_eval_toplevel
      (fun () ->
         editor#with_current_page (fun page -> page#ocaml_view#obuffer#send_to_shell ()));

    separator 1500;

    button 1400 `COMPILE_FILE "Compile Current File"
      ~icon:Icon_set.toolbar_compile_file
      (fun () ->
         browser#editor#with_current_page begin fun p ->
           if preferences#get.editor_save_all_bef_comp then editor#save_all ();
           p#compile_buffer ?join:None ()
         end);

    button 1600 `SHOW_TARGETS "Targets"
      ~icon:Icon_set.toolbar_targets
      (fun () ->
         browser#dialog_project_properties ?page_num:(Some "targets") ?show:(Some true) ());

    separator 1700;

    button 1750 `CLEAN_PROJ "Clean Project"
      browser#project_clean;

    split 1800 `CLEAN "Clean..."
      ~icon:Icon_set.toolbar_clean
      ~menu:(browser#toolbar#clean_menu browser)
      (fun () -> browser#toolbar#clean_current browser);

    separator 1850;

    split 1900 `COMPILE "Compile..."
      ~icon:Icon_set.toolbar_compile
      ~menu:(browser#toolbar#compile_menu browser)
      (fun () -> browser#toolbar#compile_current browser);

    split 2000 `BUILD "Build..."
      ~icon:Icon_set.toolbar_build
      ~menu:(browser#toolbar#build_menu browser)
      (fun () -> browser#toolbar#build_current browser);

    split 2100 `BUILD_DEP "Build with Dependencies"
      ~icon:(Printf.sprintf "  %s  " Icon_set.layers)
      ~menu:(populate_build_deps_menu browser)
      (build_default_target_with_deps browser);

    split 2200 `RUN "Run..."
      ~icon:Icon_set.toolbar_run ~color:"forestgreen"
      ~menu:(browser#toolbar#run_menu browser)
      (fun () -> browser#toolbar#run_current browser);
  ]

(** {2 Widgets} *)

(** Transparent placeholder for the menu entries without an icon. *)
let pixbuf_empty =
  let pixbuf = GdkPixbuf.create ~width:1 ~height:16 ~has_alpha:true () in
  GdkPixbuf.fill pixbuf 0l;
  GdkPixbuf.add_alpha ~transparent:(0, 0, 0) pixbuf

(** Creates the toolbar widget of an item. *)
let create_tool ~(toolbox : GPack.box) item =
  let deferred action () = Gmisclib.Idle.add action in
  match item.kind with
  | Separator ->
      (GMisc.separator `VERTICAL ~packing:toolbox#pack ())#coerce
  | Split { icon; color; menu; action } ->
      let tool = Split_button.button ~label:(Gtk_util.label_icon icon) ~packing:toolbox#pack () in
      color |> Option.iter (fun color -> tool#label#misc#modify_fg [`NORMAL, `NAME color]);
      tool#connect#clicked ~callback:(deferred action) |> ignore;
      tool#connect#popup ~callback:(fun () -> menu tool) |> ignore;
      tool#coerce
  | Button { icon; color; width; action } ->
      let button = GButton.button ~relief:`NONE ~packing:toolbox#pack () in
      begin match icon with
      | Some icon -> button#add (Gtk_util.label_icon ?width ?color icon)#coerce
      | None -> button#set_label item.label
      end;
      button#misc#set_name "menubar_button";
      button#set_focus_on_click false;
      button#connect#clicked ~callback:(deferred action) |> ignore;
      button#coerce

(** Adds to [menu] the check item that shows or hides an item of the toolbar. *)
let create_menu_entry ~(menu : GMenu.menu) item =
  let check = GMenu.check_menu_item ~active:false () in
  menu#add (check :> GMenu.menu_item);
  let box = GPack.hbox ~packing:check#add () in
  let blank_icon () =
    GMisc.image ~pixbuf:pixbuf_empty ~packing:box#pack ~xpad:3 () |> ignore
  in
  begin match item.kind with
  | Button { icon = Some icon; color; _ } ->
      Gtk_util.label_icon ?color ~width:32 ~packing:box#pack icon |> ignore
  | Button { icon = None; _ } | Split _ ->
      blank_icon ()
  | Separator ->
      blank_icon ();
      GMisc.separator `HORIZONTAL ~packing:box#add () |> ignore
  end;
  GMisc.label ~text:item.label ~xalign:0.0 ~packing:box#add () |> ignore;
  check

let set_visible_preference id visible =
  let others = List.filter ((<>) id) preferences#get.menubar_buttons in
  preferences#get.menubar_buttons <- (if visible then id :: others else others)

(** Keeps the toolbar widget and the preferences in sync with the check item. *)
let bind_visibility ~id (check : GMenu.check_menu_item) (tool : GObj.widget) =
  check#event#connect#button_release ~callback:begin fun _ ->
    check#set_active (not check#active);
    true
  end |> ignore;
  check#connect#toggled ~callback:begin fun () ->
    if check#active then tool#misc#show () else tool#misc#hide ();
    set_visible_preference id check#active
  end |> ignore;
  let active = List.mem id preferences#get.menubar_buttons in
  (* Toggle twice so that [toggled] fires even when [active] is false. *)
  check#set_active (not active);
  check#set_active active

let create_item ~menu ~toolbox item =
  let check = create_menu_entry ~menu item in
  let tool = create_tool ~toolbox item in
  bind_visibility ~id:item.id check tool;
  item.tag, tool

(** Creates the arrow button that pops up the menu of the visible items. *)
let create_menu_button ~(toolbox : GPack.box) =
  let button = GButton.button ~relief:`NONE ~packing:toolbox#pack () in
  let icon = Gtk_util.label_icon Icon_set.dots_vertical ~packing:button#add in
  button#misc#style_context#add_class "statusbar-button";
  button#set_focus_on_click false;
  let menu = GMenu.menu ~border_width:3 () in
  let cursor = Gdk.Cursor.create `ARROW in
  let set_arrow_cursor (misc : GObj.misc_ops) = Gdk.Window.set_cursor misc#window cursor in
  button#event#connect#button_press ~callback:begin fun ev ->
    let time = GdkEvent.Button.time ev in
    let pos ~x ~y ~pushed_in =
      let pointer_x, pointer_y = Gdk.Window.get_pointer_location button#misc#window in
      let area = button#misc#allocation in
      x - pointer_x + area.Gtk.x, y - pointer_y + area.Gtk.y + area.Gtk.height, pushed_in
    in
    GtkMenu.Menu.popup_at menu#as_menu ~time ~button:1 pos;
    Gmisclib.Idle.add ~prio:300 (fun () -> set_arrow_cursor menu#misc);
    false
  end |> ignore;
  button#event#connect#motion_notify ~callback:(fun _ -> set_arrow_cursor button#misc; false) |> ignore;
  menu#event#connect#motion_notify ~callback:(fun _ -> set_arrow_cursor menu#misc; false) |> ignore;
  menu#connect#deactivate ~callback:Preferences.save |> ignore;
  menu

(** Builds the toolbar and returns the function that finds a widget by its tag. *)
let populate ~browser ~packing =
  let toolbox = GPack.hbox ~border_width:2 ~spacing:3 ~packing () in
  let menu = create_menu_button ~toolbox in
  let tools = specs ~browser |> List.map (create_item ~menu ~toolbox) in
  fun tag ->
    match List.assoc_opt tag tools with
    | Some _ as tool -> tool
    | None -> assert false
