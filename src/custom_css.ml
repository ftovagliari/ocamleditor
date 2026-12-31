open Printf
open Preferences
open Settings_j

let css_provider_from_data data =
  let provider = GObj.css_provider () in
  provider#load_from_data data;
  provider

let get_editor_selection_colors () =
  let pref = Preferences.preferences#get in
  let editor_tags = pref.editor_tags in
  let default_bg_color = ?? (pref.editor_bg_color_user) in
  match List.find_opt (fun t -> t.name = "selection") editor_tags with
  | Some t ->
      let bg_color = if t.bg_default then "initial" else ?? (t.bg_color) in
      let fg_color = if t.bg_default then default_bg_color else ?? (t.color) in
      bg_color, fg_color
  | _ -> failwith ""


let tweak_sweet () =
  if String.starts_with ~prefix:"Sweet" (Gtk_theme.get_current_theme()) then {|
popover {
  border: 1px solid @theme_selected_bg_color;
}
.split-button.left:hover, .split-button.right:hover {
  color: @theme_selected_fg_color;
  background-color: @theme_selected_bg_color;
  transition: all 200ms cubic-bezier(0.25, 0.46, 0.45, 0.94);
  transition-duration: 500ms;
}
|} else ""

let current_provider = ref None

let apply () =
  let screen = Gdk.Screen.default () in
  let bg_sel_color, _ = get_editor_selection_colors() in
  current_provider := Some begin
      css_provider_from_data (sprintf {|
        .windowbutton.close:hover { background-color: red; color: white; }
        #main-toolbar {
          padding: 0px;
          margin: 0px;
        }
        #main-toolbar > * {
          padding: 0px;
          margin: 1px 5px 1px 5px;
        }

        .search-results-toolbar label {
          padding: 0px;
          margin: 0px;
        }
        .search-results-toolbar button {
          padding: 0px;
          margin: 0px 1px 0px 1px;
          min-width: 30px;
          min-height: 24px;
        }
        .search-results-toolbar separator { margin: 0px 5px 0px 5px; }

        .split-button {
          padding: 0px;
          margin: 2px 0px 2px 0px;
          border: 1px solid alpha(@borders, 0);
        }
        .split-button.menu-only.right {
          padding: 0px 0px 0px 5px;
        }
        .split-button.menu-item:first-child {
          font-weight: 900;
        }
        .split-button.left.pressed,
        .split-button.right.pressed {
          background-image:none;
          background-color: shade(@theme_bg_color, 0.5);
        }
        .split-button.menu-item, menu menuitem {
          margin: 0px;
          padding: 3px 21px 3px 21px;
          color: @theme_fg_color;
        }
        .split-button.menu-item:hover, menu menuitem:hover {
          color: @theme_selected_fg_color;
          background-color: @theme_selected_bg_color;
        }
        .split-button.menu {
          margin: 3px;
          padding: 0px;
        }
        .split-button.left,
        .split-button.right {
          background-color: @theme_bg_color;
          padding: 0px 5px 0px 5px;
        }
        .split-button.right.hover, .split-button.right:checked {
          color: alpha(currentColor, 0.38);
        }




        .split-button.right {
          background-color: alpha(currentColor, 0.0);
        }
        .split-button.hover {
          margin: 3px 0px 3px 0px;
          border-color: @borders;
        }




        .editor-scrollbar scrollbar slider { min-width: 21px; border-radius: 2px;}
        .editor-scrollbar scrollbar:hover,
        .editor-scrollbar scrollbar.hovering {
          opacity: 0.5;
        }
        .outline-button button {
          padding: 3px;
          margin: 0px;
          min-width: 0px;
          min-height: 0px;
        }
        .statusbar-button {
          padding: 1px 5px 1px 5px;
          margin: 0px;
          min-width: 0px;
          min-height: 0px;
        }
        .statusbar-button .combo {
          padding: 0px 5px 0px 5px;
        }
        window.dialog-window { border: 1px solid @theme_selected_bg_color; }
        box.incremental-search { background-color: @theme_bg_color; border: 1px solid @theme_selected_bg_color; padding: 5px}
        box.incremental-search-hidden { opacity: 0.0}
        box.incremental-search-visible { opacity: 1.0}

        popover.no-arrow {
          background-color: transparent;
          border: none;
          margin: 0px;
        }
        popover.no-arrow > box {
          border: 1px solid @borders;
          background-color: @theme_base_color;
        }
        popover.quick-info {
          border: 1px solid @borders;
          background-color: @theme_base_color;
        }
        window.quick-info-window, window.completion { border: 1px solid @insensitive_fg_color; border-radius: 8px; }
        window.quick-info-window box, window.completion box { margin: 3px; }
        window.quick-info-window separator, window.completion separator { background-color: @insensitive_fg_color; }
        notebook#messages #tab-close-button {
          padding: 0px;
          margin: 0px;
          min-width: 0px;
          min-height: 0px;
        }
        notebook#messages > header > tabs > tab {
          padding: 1px 5px 3px 5px;
        }
        notebook > header.right > tabs > tab {
          padding: 3px 5px 3px 8px;
        }

        /* Tweaks for Sweet themes */
        %s

      |} (tweak_sweet()))
    end#as_css_provider;
  !current_provider |> Option.iter (fun provider ->
      GtkData.StyleContext.add_provider_for_screen screen provider
        GtkData.StyleContext.ProviderPriority.application)

let remove () =
  let screen = Gdk.Screen.default () in
  !current_provider |> Option.iter (fun provider ->
      GtkData.StyleContext.remove_provider_for_screen screen provider)

let _ =
  Preferences.preferences#connect#changed ~callback:(fun _ -> remove (); apply ()) |> ignore;
