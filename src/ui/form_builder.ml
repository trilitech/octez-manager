(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2025-2026 Nomadic Labs <contact@nomadic-labs.com>            *)
(*                                                                            *)
(******************************************************************************)

open Octez_manager_lib
module Widgets = Miaou_widgets_display.Widgets
module Table_widget = Miaou_widgets_display.Table_widget
module Focus_ring = Miaou_internals.Focus_ring

(*****************************************************************************)
(*                             TYPE DEFINITIONS                              *)
(*****************************************************************************)

(** Internal field representation with existential type for value. *)
type ('model, 'value) field_internal = {
  label : string;
  hint : string option;  (** Help text describing the field's purpose *)
  get : 'model -> 'value;
  set : 'value -> 'model -> 'model; [@warning "-69"]
  to_string : 'value -> string;
  display : ('model -> string) option;
  validate : 'model -> bool;
  validate_msg : 'model -> string option;
  edit : 'model ref -> unit;
}

(** Existentially wrapped field (hides the 'value type parameter). *)
type 'model field = Field : ('model, 'value) field_internal -> 'model field

(** Add a hint to a field. *)
let with_hint hint (Field f) = Field {f with hint = Some hint}

let display_value (Field f) model =
  match f.display with
  | Some display -> display model
  | None -> f.to_string (f.get model)

type 'model pre_submit_modal_config =
  | PreSubmitModal : {
      title : string;
      message : string option;
      choices : 'choice list;
      to_string : 'choice -> string;
      on_choice : 'choice -> 'model -> 'model;
    }
      -> 'model pre_submit_modal_config

type 'model spec = {
  title : string;
  initial_model : unit -> 'model;  (** Called to get fresh initial values *)
  fields : 'model -> 'model field list;
      (** Dynamic field generation - called with current model to allow
          conditional fields (e.g., read-only in edit mode) *)
  on_init : ('model -> unit) option;
  on_refresh : ('model -> unit) option;
  pre_submit :
    ('model ->
    (unit, [`Msg of string | `Modal of string * (unit -> unit)]) result)
    option;
  pre_submit_modal : ('model -> 'model pre_submit_modal_config option) option;
  on_submit : 'model -> (unit, [`Msg of string]) result;
}

(*****************************************************************************)
(*                                FIELD HELPERS                              *)
(*****************************************************************************)

let make_field ?display ~label ~get ~set ~to_string ~validate ~validate_msg
    ~edit () =
  Field
    {
      label;
      hint = None;
      get;
      set;
      to_string;
      display;
      validate;
      validate_msg;
      edit;
    }

let text ~label ~get ~set =
  let to_string v = v in
  let validate _ = true in
  let validate_msg _ = None in
  let edit model_ref =
    let initial = get !model_ref in
    let on_submit v = model_ref := set v !model_ref in
    Modal_helpers.prompt_text_modal ~title:label ~initial ~on_submit ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let validated_text ~label ~get ~set ~validate =
  let to_string v = v in
  let validate_fn model =
    match validate model with Ok () -> true | Error _ -> false
  in
  let validate_msg model =
    match validate model with Ok () -> None | Error msg -> Some msg
  in
  let edit model_ref =
    let initial = get !model_ref in
    let on_submit v = model_ref := set v !model_ref in
    let validator v =
      let temp_model = set v !model_ref in
      validate temp_model
    in
    Modal_helpers.prompt_validated_text_modal
      ~title:label
      ~initial
      ~validator
      ~on_submit
      ()
  in
  make_field
    ~label
    ~get
    ~set
    ~to_string
    ~validate:validate_fn
    ~validate_msg
    ~edit
    ()

let toggle ~label ~get ~set =
  let to_string = string_of_bool in
  let validate _ = true in
  let validate_msg _ = None in
  let edit model_ref =
    let current = get !model_ref in
    model_ref := set (not current) !model_ref
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let choice ~label ~get ~set ~to_string ~items =
  let validate _ = true in
  let validate_msg _ = None in
  let edit model_ref =
    let on_select v = model_ref := set v !model_ref in
    Modal_helpers.open_choice_modal ~title:label ~items ~to_string ~on_select ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let dynamic_choice ~label ~get ~set ~to_string ~get_items =
  let validate _ = true in
  let validate_msg _ = None in
  let edit model_ref =
    let items = get_items !model_ref in
    let on_select v = model_ref := set v !model_ref in
    Modal_helpers.open_choice_modal ~title:label ~items ~to_string ~on_select ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let readonly ~label ~get =
  let set _ m = m in
  let to_string v = v in
  let validate _ = true in
  let validate_msg _ = None in
  let edit _ = () in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let custom ~label ~get ~edit ?display ?(validate = fun _ -> true)
    ?(validate_msg = fun _ -> None) () =
  let set _ m = m in
  let to_string v = v in
  make_field
    ?display
    ~label
    ~get
    ~set
    ~to_string
    ~validate
    ~validate_msg
    ~edit
    ()

let node_data_dir ~label ~get ~set ?(validate = fun _ -> true)
    ?(validate_msg = fun _ -> None) () =
  let to_string v = v in
  let edit model_ref =
    let on_select path = model_ref := set path !model_ref in
    Modal_helpers.select_node_data_dir_modal ~on_select ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let client_base_dir ~label ~get ~set ?(validate = fun _ -> true) () =
  let to_string v = v in
  let validate_msg _ = None in
  let edit model_ref =
    let on_select path = model_ref := set path !model_ref in
    Modal_helpers.select_client_base_dir_modal ~on_select ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let custom_field ~label ~get ~set ~validate ~validate_msg ~edit () =
  let to_string v = v in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let app_bin_dir ~label ~get ~set ?(validate = fun _ -> true) () =
  let to_string v = v in
  let validate_msg _ = None in
  let internal_set v m =
    (* For direct programmatic updates, use Raw_path as fallback *)
    set v (Binary_registry.Raw_path v) m
  in
  let edit model_ref =
    let on_select (path, bin_source) =
      model_ref := set path bin_source !model_ref
    in
    Modal_helpers.select_app_bin_dir_modal ~on_select ()
  in
  make_field
    ~label
    ~get
    ~set:internal_set
    ~to_string
    ~validate
    ~validate_msg
    ~edit
    ()

let extra_args ?baker_mode ~label ~get_args ~set_args ~get_bin_dir ~binary
    ?subcommand () =
  let to_string args = if args = "" then "(none)" else args in
  let validate _ = true in
  let validate_msg _ = None in
  let get = get_args in
  let set args m = set_args args m in
  let edit model_ref =
    let app_bin_dir = get_bin_dir !model_ref in
    let initial_args = get_args !model_ref in
    let on_apply tokens =
      let arg_str = String.concat " " tokens in
      model_ref := set_args arg_str !model_ref
    in
    (* Call appropriate help function based on binary and subcommand *)
    match (binary, subcommand) with
    | "octez-node", _ ->
        Binary_help_explorer.open_node_run_help
          ~app_bin_dir
          ~initial_args
          ~on_apply
    | "octez-baker", Some ["run"; "accuser"] ->
        Binary_help_explorer.open_accuser_run_help
          ~app_bin_dir
          ~initial_args
          ~on_apply
    | "octez-dal-node", Some ["run"] ->
        Binary_help_explorer.open_dal_run_help
          ~app_bin_dir
          ~initial_args
          ~on_apply
    | "octez-index", _ ->
        Binary_help_explorer.open_index_run_help
          ~app_bin_dir
          ~initial_args
          ~on_apply
    | "octez-baker", _ ->
        let mode =
          match baker_mode with None -> `Local | Some f -> f !model_ref
        in
        Binary_help_explorer.open_baker_run_help
          ~app_bin_dir
          ~mode
          ~initial_args
          ~on_apply
    | _ ->
        (* Generic fallback - show error for now *)
        Modal_helpers.show_error
          ~title:"Extra Args"
          (Printf.sprintf "Binary help not available for %s" binary)
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

(** Helper to parse host:port *)
let parse_host_port s =
  match String.split_on_char ':' s with
  | [host; port] -> (
      try
        let p = int_of_string (String.trim port) in
        if p > 0 && p < 65536 && String.trim host <> "" then Ok ()
        else Error "Port must be between 1 and 65535"
      with _ -> Error "Invalid port number")
  | _ -> Error "Format must be host:port (e.g., 127.0.0.1:8732)"

let endpoint ~label ~get ~set ?default_port:(_ = 8732) () =
  let to_string v = v in
  let validate model =
    let v = get model in
    if String.trim v = "" then true (* Allow empty *)
    else match parse_host_port v with Ok () -> true | Error _ -> false
  in
  let validate_msg model =
    let v = get model in
    if String.trim v = "" then None
    else match parse_host_port v with Ok () -> None | Error msg -> Some msg
  in
  let edit model_ref =
    let initial = get !model_ref in
    let validator v = if String.trim v = "" then Ok () else parse_host_port v in
    Modal_helpers.prompt_validated_text_modal
      ~title:label
      ~initial
      ~validator
      ~on_submit:(fun v -> model_ref := set v !model_ref)
      ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let service_or_endpoint ~label ~role ~get ~set
    ?(external_label = "External endpoint...")
    ?(endpoint_validator = parse_host_port) () =
  let to_string = function
    | `None -> "(none)"
    | `Service inst -> inst
    | `Endpoint ep -> ep
  in
  let validate model =
    match get model with
    | `None -> true
    | `Service _ -> true
    | `Endpoint ep -> (
        match endpoint_validator ep with Ok () -> true | Error _ -> false)
  in
  let validate_msg model =
    match get model with
    | `Endpoint ep -> (
        match endpoint_validator ep with Ok () -> None | Error msg -> Some msg)
    | _ -> None
  in
  let edit model_ref =
    (* Get list of services with matching role *)
    let open Octez_manager_lib in
    let services = Form_builder_common.cached_service_states () in
    let matching_services =
      services
      |> List.filter (fun s -> s.Data.Service_state.service.Service.role = role)
    in
    let service_items = List.map (fun s -> `Service s) matching_services in
    let items = [`None] @ service_items @ [`External] in

    let to_string_item = function
      | `None -> "None"
      | `Service s ->
          let svc = s.Data.Service_state.service in
          Printf.sprintf "%s (%s)" svc.Service.instance svc.Service.network
      | `External -> external_label
    in

    let on_select = function
      | `None -> model_ref := set `None !model_ref
      | `Service s ->
          let inst = s.Data.Service_state.service.Service.instance in
          model_ref := set (`Service inst) !model_ref
      | `External ->
          let initial =
            match get !model_ref with `Endpoint ep -> ep | _ -> ""
          in
          Modal_helpers.prompt_validated_text_modal
            ~title:label
            ~initial
            ~validator:endpoint_validator
            ~on_submit:(fun ep -> model_ref := set (`Endpoint ep) !model_ref)
            ()
    in
    Modal_helpers.open_choice_modal
      ~title:label
      ~items
      ~to_string:to_string_item
      ~on_select
      ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

let string_list ~label ~get ~set ?(get_suggestions = fun _ -> [])
    ?(item_validator = fun _ -> Ok ()) () =
  let to_string lst =
    match lst with
    | [] -> "(none)"
    | [a] -> a
    | [a; b] -> a ^ ", " ^ b
    | _ -> Printf.sprintf "%d selected" (List.length lst)
  in
  let validate _ = true in
  let validate_msg _ = None in
  let edit model_ref =
    let build_items () =
      let current = get !model_ref in
      let suggestions = get_suggestions !model_ref in
      (* Available suggestions that can be toggled *)
      let suggestion_items = List.map (fun s -> `Toggle s) suggestions in
      (* Current items that can be removed *)
      let remove_items = List.map (fun item -> `Remove item) current in
      let clear_item = if current = [] then [] else [`Clear] in
      suggestion_items @ [`Add] @ clear_item @ remove_items
    in

    let to_string_item = function
      | `Toggle item ->
          let current = get !model_ref in
          let checked = List.mem item current in
          let checkbox = if checked then "[x]" else "[ ]" in
          Printf.sprintf "%s %s" checkbox item
      | `Add -> "Add item (manual)"
      | `Clear -> "Clear all"
      | `Remove item -> "Remove: " ^ item
    in

    let on_select = function
      | `Toggle item ->
          let current = get !model_ref in
          let updated =
            if List.mem item current then
              List.filter (fun x -> x <> item) current
            else current @ [item]
          in
          model_ref := set updated !model_ref ;
          `KeepOpen
      | `Add ->
          Modal_helpers.prompt_validated_text_modal
            ~title:("Add " ^ label)
            ~validator:(fun v ->
              if String.trim v = "" then Error "Cannot be empty"
              else item_validator v)
            ~on_submit:(fun v ->
              let v = String.trim v in
              let current = get !model_ref in
              if not (List.mem v current) then
                model_ref := set (current @ [v]) !model_ref)
            () ;
          `KeepOpen
      | `Clear ->
          model_ref := set [] !model_ref ;
          `KeepOpen
      | `Remove item ->
          let current = get !model_ref in
          model_ref := set (List.filter (fun x -> x <> item) current) !model_ref ;
          `KeepOpen
    in
    Modal_helpers.open_multiselect_modal
      ~title:label
      ~items:build_items
      ~to_string:to_string_item
      ~on_select
      ()
  in
  make_field ~label ~get ~set ~to_string ~validate ~validate_msg ~edit ()

(*****************************************************************************)
(*                                  FUNCTOR                                  *)
(*****************************************************************************)

module Navigation = Miaou.Core.Navigation

module Make_with_confirmation (Confirmation : sig
  val label : string

  val ready_banner : string

  val hint : string
end) (S : sig
  type model

  val spec : model spec
end) =
struct
  type state = {
    model_ref : S.model ref;
    focus : Focus_ring.t;
    initial_values : (string * string) list;
        (** Per-field (label, value) snapshot taken at init, used to
            detect unsaved edits when leaving the form. *)
  }

  type msg = unit

  type key_binding = state Miaou.Core.Tui_page.key_binding_desc

  type pstate = state Navigation.t

  (** Build focus ring from current fields. Last slot is always "submit". *)
  let build_focus_ring model =
    let fields = S.spec.fields model in
    let slot_ids = List.map (fun (Field f) -> f.label) fields @ ["submit"] in
    Focus_ring.create slot_ids

  (** Get cursor index from focus ring for table rendering. *)
  let cursor_of_focus s =
    match Focus_ring.current_index s.focus with Some i -> i | None -> 0

  (** Snapshot of every field's (label, value), used to detect
      unsaved edits. *)
  let field_values model =
    S.spec.fields model
    |> List.map (fun (Field f) -> (f.label, f.to_string (f.get model)))

  let is_dirty s =
    let pair_equal (l1, v1) (l2, v2) =
      String.equal l1 l2 && String.equal v1 v2
    in
    not (List.equal pair_equal s.initial_values (field_values !(s.model_ref)))

  let init () =
    let model_ref = ref (S.spec.initial_model ()) in
    let focus = build_focus_ring !model_ref in
    let s = {model_ref; focus; initial_values = field_values !model_ref} in
    (* Call on_init hook if provided *)
    (match S.spec.on_init with Some f -> f !model_ref | None -> ()) ;
    Navigation.make s

  let update ps _ = ps

  let refresh ps =
    (* Check for pending navigation from Context (set by modal callbacks) *)
    let ps =
      match Context.consume_navigation () with
      | Some (Context.Goto p) -> Navigation.goto p ps
      | Some Context.Back -> Navigation.back ps
      | Some Context.Quit -> Navigation.quit ps
      | None -> ps
    in
    (* Call on_refresh hook if provided *)
    let s = ps.Navigation.s in
    (match S.spec.on_refresh with Some f -> f !(s.model_ref) | None -> ()) ;
    (* Rebuild focus ring if fields changed (preserves focus position if possible) *)
    let new_ring = build_focus_ring !(s.model_ref) in
    let new_focus =
      match Focus_ring.current s.focus with
      | Some id -> Focus_ring.focus new_ring id
      | None -> new_ring
    in
    Navigation.update (fun s -> {s with focus = new_focus}) ps

  let move_state s delta =
    let direction = if delta > 0 then `Next else `Prev in
    let steps = abs delta in
    let focus =
      List.fold_left
        (fun f _ -> Focus_ring.move f direction)
        s.focus
        (List.init steps (fun i -> i))
    in
    {s with focus}

  let rec submit s =
    let model = !(s.model_ref) in
    let fields = S.spec.fields model in
    (* Check all validations before submitting *)
    let validation_errors =
      List.filter_map
        (fun (Field f) ->
          if f.validate model then None else Some (f.label, f.validate_msg model))
        fields
    in
    match validation_errors with
    | (label, Some msg) :: _ ->
        Modal_helpers.show_error
          ~title:"Validation Failed"
          (Printf.sprintf "%s: %s" label msg) ;
        s
    | (label, None) :: _ ->
        Modal_helpers.show_error
          ~title:"Validation Failed"
          (Printf.sprintf "%s is invalid" label) ;
        s
    | [] -> (
        (* Check if we need to show a pre-submission modal *)
        match S.spec.pre_submit_modal with
        | Some modal_fn -> (
            match modal_fn model with
            | Some (PreSubmitModal modal_config) ->
                (* Show choice modal, update model, and auto-submit on selection *)
                let on_select choice =
                  let updated_model =
                    modal_config.on_choice choice !(s.model_ref)
                  in
                  s.model_ref := updated_model ;
                  (* Auto-submit after choice - ignore returned state since we
                     can't update it from this callback *)
                  ignore (proceed_with_submission s updated_model)
                in
                Modal_helpers.open_choice_modal
                  ~title:modal_config.title
                  ~items:modal_config.choices
                  ~to_string:modal_config.to_string
                  ~on_select
                  () ;
                s
            | None ->
                (* No modal needed, proceed with normal submission *)
                proceed_with_submission s model)
        | None ->
            (* No pre-submit modal configured, proceed normally *)
            proceed_with_submission s model)

  and proceed_with_submission s model =
    (* Run pre-submission validation if provided *)
    match S.spec.pre_submit with
    | Some pre_fn -> (
        match pre_fn model with
        | Ok () -> (
            (* Pre-validation passed, proceed with submission *)
            match S.spec.on_submit model with
            | Ok () ->
                Context.mark_instances_dirty () ;
                (* Reset form to fresh initial values for next use *)
                s.model_ref := S.spec.initial_model () ;
                (* Return to the shell; instances tab will refresh via dirty flag *)
                Context.set_pending_tab Context.Tab_instances ;
                Context.navigate_back () ;
                s
            | Error (`Msg msg) ->
                Modal_helpers.show_error ~title:"Installation Failed" msg ;
                s)
        | Error (`Msg msg) ->
            Modal_helpers.show_error ~title:"Validation Failed" msg ;
            s
        | Error (`Modal (_title, action)) ->
            (* Pre-validation wants to show a modal (e.g., "Keep or Refresh data?") *)
            action () ;
            s)
    | None -> (
        (* No pre-validation, proceed directly *)
        match S.spec.on_submit model with
        | Ok () ->
            Context.mark_instances_dirty () ;
            (* Reset form to fresh initial values for next use *)
            s.model_ref := S.spec.initial_model () ;
            (* Return to the shell; instances tab will refresh via dirty flag *)
            Context.set_pending_tab Context.Tab_instances ;
            Context.navigate_back () ;
            s
        | Error (`Msg msg) ->
            Modal_helpers.show_error ~title:"Installation Failed" msg ;
            s)

  let enter s =
    let fields = S.spec.fields !(s.model_ref) in
    let cursor = cursor_of_focus s in
    if cursor < List.length fields then (
      let (Field field) = List.nth fields cursor in
      field.edit s.model_ref ;
      s)
    else submit s

  let view ps ~focus:_ ~size =
    let s = ps.Navigation.s in
    let model = !(s.model_ref) in
    let fields = S.spec.fields model in
    let cols = size.LTerm_geom.cols in
    (* Truncate string to max length with ellipsis (keeps prefix) *)
    let truncate max_len s =
      if String.length s <= max_len then s
      else String.sub s 0 (max_len - 1) ^ "…"
    in
    (* Truncate path to max length, keeping the suffix (end of path) *)
    let truncate_path max_len s =
      if String.length s <= max_len then s
      else "…" ^ String.sub s (String.length s - max_len + 1) (max_len - 1)
    in
    (* Smart truncate: use path truncation for paths, regular for others *)
    let smart_truncate max_len s =
      if String.length s <= max_len then s
      else if String.length s > 0 && s.[0] = '/' then truncate_path max_len s
      else truncate max_len s
    in
    (* Calculate available space for value column based on terminal width *)
    (* Be conservative to account for table borders, padding, and parameter column *)
    let value_space = max 20 (cols / 2) in
    let err_msg_space = max 15 (value_space * 2 / 3) in
    let value_truncate = max 10 (value_space / 3) in
    (* Validate each field once and collect results *)
    let field_results =
      fields
      |> List.map (fun (Field f as field) ->
          let ok = f.validate model in
          let value_str = display_value field model in
          let formatted_value =
            if ok then Ui_fmt.text "%s" (smart_truncate value_space value_str)
            else
              (* Show value and short error message *)
              let err_msg =
                match f.validate_msg model with
                | Some msg -> " ⚠ " ^ truncate err_msg_space msg
                | None -> " ⚠ invalid"
              in
              Widgets.themed_warning
                (truncate value_truncate value_str ^ err_msg)
          in
          let label = Ui_fmt.text "%s" f.label in
          (label, formatted_value, ok))
    in
    let all_valid = List.for_all (fun (_, _, ok) -> ok) field_results in
    let rows =
      field_results
      |> List.map (fun (label, value, ok) ->
          let status = if ok then Ui_fmt.success "✓" else Ui_fmt.error "✗" in
          (label, value, status))
    in
    let confirm_row =
      ( Ui_fmt.text "%s" Confirmation.label,
        (if all_valid then Ui_fmt.success "Ready" else Ui_fmt.error "Incomplete"),
        if all_valid then Ui_fmt.success "✓" else Ui_fmt.error "✗" )
    in
    let all_rows = rows @ [confirm_row] in
    let columns =
      [
        {
          Table_widget.Table.header = "Parameter";
          to_string = (fun (l, _, _) -> l);
        };
        {header = "Value"; to_string = (fun (_, v, _) -> v)};
        {header = "S"; to_string = (fun (_, _, st) -> st)};
      ]
    in
    let table =
      Table_widget.Table.create
        ~cols:size.LTerm_geom.cols
        ~columns
        ~rows:all_rows
        ()
    in
    let table = Table_widget.Table.move_cursor table (cursor_of_focus s) in
    let status_banner =
      if all_valid then Widgets.themed_success Confirmation.ready_banner
      else Widgets.themed_error " ⚠ Form incomplete "
    in
    (* Get hint for current field and set it for Help_hint modal *)
    (* If field is invalid, show validation error instead of hint *)
    let cursor = cursor_of_focus s in
    let current_hint =
      if cursor < List.length fields then
        let (Field f) = List.nth fields cursor in
        if f.validate model then f.hint
        else
          (* Show validation error message *)
          match f.validate_msg model with
          | Some msg -> Some ("⚠ " ^ msg)
          | None -> Some "⚠ This field is invalid"
      else Some Confirmation.hint
    in
    Miaou.Core.Help_hint.set current_hint ;
    let title_line = Widgets.themed_primary S.spec.title in
    let header = [title_line; status_banner] in
    let footer =
      match current_hint with
      | Some hint -> [Widgets.themed_muted (Printf.sprintf "  %s" hint)]
      | None -> []
    in
    Themed_page.render_layout ~size ~header ~footer ~child:(fun _ ->
        Table_widget.Table.render table)

  (** Leave the form via Esc. If the user has unsaved edits, ask for
      confirmation instead of silently discarding them. *)
  let leave ps =
    if is_dirty ps.Navigation.s then (
      Modal_helpers.confirm_modal
        ~title:"Discard changes?"
        ~message:"You have unsaved changes. Leave and discard them?"
        ~on_result:(fun confirmed -> if confirmed then Context.navigate_back ())
        () ;
      refresh ps)
    else Navigation.back ps

  let handle_modal_key ps key ~size:_ =
    Miaou.Core.Modal_manager.handle_key key ;
    refresh ps

  let handle_key ps key ~size:_ =
    if Miaou.Core.Modal_manager.has_active () then (
      Miaou.Core.Modal_manager.handle_key key ;
      refresh ps)
    else
      (* Try Focus_ring key handling first (Tab/Shift+Tab) *)
      let s = ps.Navigation.s in
      let focus, result = Focus_ring.handle_key s.focus ~key in
      match result with
      | `Handled -> Navigation.update (fun s -> {s with focus}) ps
      | `Bubble -> (
          match Miaou.Core.Keys.of_string key with
          | Some Miaou.Core.Keys.Escape -> leave ps
          | Some Miaou.Core.Keys.Up ->
              Navigation.update (fun s -> move_state s (-1)) ps
          | Some Miaou.Core.Keys.Down ->
              Navigation.update (fun s -> move_state s 1) ps
          | Some Miaou.Core.Keys.Enter -> Navigation.update enter ps
          | _ -> ps)

  let has_modal _ = Miaou.Core.Modal_manager.has_active ()

  let service_select ps _ = ps

  let service_cycle ps _ = refresh ps

  let back ps = Navigation.back ps

  let move ps delta = Navigation.update (fun s -> move_state s delta) ps

  let keymap _ps =
    let noop ps = ps in
    let kb key help =
      {Miaou.Core.Tui_page.key; action = noop; help; display_only = true}
    in
    [
      kb "Tab/S-Tab" "Next/prev field";
      kb "↑/↓" "Navigate";
      kb "Tab" "Navigate";
      kb "Enter" "Edit / Submit";
      kb "Esc" "Back";
      kb "?" "Help";
    ]

  let on_key ps key ~size:_ =
    if Miaou.Core.Modal_manager.has_active () then (
      Miaou.Core.Modal_manager.handle_key (Miaou.Core.Keys.to_string key) ;
      (refresh ps, Miaou_interfaces.Key_event.Handled))
    else
      let key_str = Miaou.Core.Keys.to_string key in
      (* Try global shortcuts first (?, m, etc.) *)
      match Global_shortcuts.handle key_str with
      | Global_shortcuts.Handled -> (ps, Miaou_interfaces.Key_event.Handled)
      | Global_shortcuts.NotGlobal -> (
          let s = ps.Navigation.s in
          let focus, result = Focus_ring.handle_key s.focus ~key:key_str in
          match result with
          | `Handled ->
              ( Navigation.update (fun s -> {s with focus}) ps,
                Miaou_interfaces.Key_event.Handled )
          | `Bubble -> (
              match key with
              | Miaou.Core.Keys.Escape ->
                  (leave ps, Miaou_interfaces.Key_event.Handled)
              | Miaou.Core.Keys.Up ->
                  ( Navigation.update (fun s -> move_state s (-1)) ps,
                    Miaou_interfaces.Key_event.Handled )
              | Miaou.Core.Keys.Down ->
                  ( Navigation.update (fun s -> move_state s 1) ps,
                    Miaou_interfaces.Key_event.Handled )
              | Miaou.Core.Keys.Enter ->
                  ( Navigation.update enter ps,
                    Miaou_interfaces.Key_event.Handled )
              | _ -> (ps, Miaou_interfaces.Key_event.Bubble)))

  let on_modal_key ps key ~size =
    let ps' = handle_modal_key ps (Miaou.Core.Keys.to_string key) ~size in
    (ps', Miaou_interfaces.Key_event.Handled)

  let key_hints _ps =
    Miaou.Core.Tui_page.
      [
        {key = "↑/↓"; help = "Navigate"};
        {key = "Enter"; help = "Edit / Submit"};
        {key = "Esc"; help = "Back"};
        {key = "?"; help = "Help"};
      ]

  let handled_keys () = Miaou.Core.Keys.[Up; Down; Tab; Enter; Escape]
end

module Make = Make_with_confirmation (struct
  let label = "Confirm & Install"

  let ready_banner = " ✓ Form is valid - ready to install! "

  let hint = "Press Enter to install the service"
end)

(*****************************************************************************)
(*                            TESTING UTILITIES                              *)
(*****************************************************************************)

module For_tests = struct
  let parse_host_port = parse_host_port

  let field_validate (Field f) model = f.validate model

  let field_validate_msg (Field f) model = f.validate_msg model

  let field_label (Field f) = f.label

  let field_hint (Field f) = f.hint

  let field_get_string = display_value
end
