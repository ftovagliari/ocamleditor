open Printf
open Project_template
open Utils

type field_widgets = {
  label : GMisc.label;
  entry : GEdit.entry;
  browse_btn : GButton.button option;
}

let make_labeled_entry
    ~(label : string)
    ?(text : string = "")
    ?(browse : bool = false)
    ?(dialog_title : string = "Select folder")
    () : field_widgets =
  let markup = Printf.sprintf "<small>%s</small>" (Glib.Markup.escape_text label) in
  let lbl = GMisc.label ~markup ~xalign:0.0 () in

  let entry = GEdit.entry ~text () in
  entry#set_hexpand true;

  let browse_btn =
    if browse then begin
      let button = GButton.button ~label:"..." () in
      button#connect#clicked ~callback:begin fun () ->
        let dialog = GWindow.file_chooser_dialog
            ~action:`SELECT_FOLDER
            ~title:dialog_title ()
        in
        dialog#add_button_stock `CANCEL `CANCEL;
        dialog#add_select_button_stock `OPEN `OPEN;
        (match dialog#run () with
         | `OPEN ->
             (match dialog#filename with
              | Some dir -> entry#set_text dir
              | None -> ())
         | `DELETE_EVENT | `CANCEL -> ());
        dialog#destroy ()
      end |> ignore;
      Some button
    end else
      None
  in
  { label = lbl; entry; browse_btn }

let attach_field ~(grid : GPack.grid) ~(row : int) (f : field_widgets) =
  match f.browse_btn with
  | Some btn ->
      grid#attach ~left:0 ~top:row ~width:2 f.label#coerce;
      grid#attach ~left:0 ~top:(row + 1) ~width:1 f.entry#coerce;
      grid#attach ~left:1 ~top:(row + 1) ~width:1 btn#coerce
  | None ->
      grid#attach ~left:0 ~top:row ~width:2 f.label#coerce;
      grid#attach ~left:0 ~top:(row + 1) ~width:2 f.entry#coerce

let cols = new GTree.column_list
let col_name = cols#add Gobject.Data.string
let col_descr = cols#add Gobject.Data.string

class widget ?packing () =
  let box = GPack.hbox ?packing () in
  let sw = GBin.scrolled_window ~shadow_type:`NONE ~hpolicy:`AUTOMATIC ~vpolicy:`AUTOMATIC ~width:300 ~height:400 ~packing:box#pack () in
  let model = GTree.tree_store cols in
  let view = GTree.view ~model ~headers_visible:true ~enable_search:true ~packing:sw#add () in
  let renderer_name = GTree.cell_renderer_text [`WRAP_MODE `WORD; `WRAP_WIDTH 100; `HEIGHT 70; `XPAD 0; `YPAD 0] in
  let vc = GTree.view_column ~title:"Templates" () in
  let grid = GPack.grid ~border_width:8 ~row_spacings:8 ~col_spacings:5 ~packing:box#add () in
  let field_dir = make_labeled_entry ~label:"Parent folder" ~text:App_config.user_home ~browse:true () in
  let field_name = make_labeled_entry ~label:"Project name" ~browse:false () in
  object (self)
    inherit GObj.widget box#as_widget
    val mutable template = None
    val mutable user_edit_name = false
    initializer
      attach_field ~grid ~row:0 field_dir;
      attach_field ~grid ~row:2 field_name;
      field_dir.entry#set_editable false;
      vc#pack ~expand:true renderer_name;
      vc#add_attribute renderer_name "markup" col_name;
      view#append_column vc |> ignore;
      view#selection#set_mode `SINGLE;
      vc#set_cell_data_func renderer_name begin fun (model : GTree.model) row ->
        let name = model#get ~row ~column:col_name in
        let descr = model#get ~row ~column:col_descr in
        let markup =
          sprintf "<b>%s</b>\n<small><span alpha='62%%'>%s</span></small>"
            (Glib.Markup.escape_text name) (Glib.Markup.escape_text descr) in
        renderer_name#set_properties [ `MARKUP markup ]
      end;
      Project_template.all
      |> List.iter begin fun t ->
        let row = model#append () in
        model#set ~row ~column:col_name t.name;
        model#set ~row ~column:col_descr t.description;
      end;
      let sig_entry_name = ref None in
      sig_entry_name := Some (field_name.entry#connect#changed ~callback:(fun () ->
          user_edit_name <- true));
      view#selection#connect#changed ~callback:begin fun () ->
        match view#selection#get_selected_rows with
        | path :: _ ->
            let row = model#get_iter path in
            let name = model#get ~row ~column:col_name in
            template <- Project_template.all |> List.find_opt (fun t -> t.name = name);
            template |> Option.iter begin fun t ->
              let rec mkname base n =
                if n = 100 then (failwith __FUNCTION__);
                let name = sprintf "%s_%d" base n in
                if not (Sys.file_exists (field_dir.entry#text // name)) then name else (mkname base (n + 1))
              in
              let name = mkname (Str.global_replace (!~ "[\r\n\t ]+") "_" t.Project_template.name) 0 in
              if not user_edit_name then begin
                !sig_entry_name |> Option.iter field_name.entry#misc#handler_block;
                field_name.entry#set_text name;
                !sig_entry_name |> Option.iter field_name.entry#misc#handler_unblock;
              end
            end;
        | [] -> ()
      end |> ignore

    method template = template
    method project_dir = field_dir.entry#text
    method project_name = field_name.entry#text
  end

let window () =
  let window = GWindow.dialog ~title:"New Project from Template..." ~modal:true ~width:1000 ~show:false () in
  let widget = new widget ~packing:window#vbox#add () in
  window#vbox#set_spacing 8;
  window#add_button "OK" `Ok;
  window#add_button "Cancel" `Cancel;
  window#resize ~width:1 ~height:1;
  match window#run() with
  | `Ok ->
      let dir = widget#project_dir in
      let name = widget#project_name in
      window#destroy();
      widget#template |> Option.map (fun templ -> dir, name, templ);
  | _ ->
      window#destroy();
      None
