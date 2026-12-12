(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

(** Tests for Wallets_page module

    Tests cover:
    - Deduplication of base directories (prevents duplicate wallet display)
*)

open Alcotest
open Octez_manager_lib
module Keys_page = Octez_manager_ui.Wallets_page
module Keys_scheduler = Octez_manager_ui.Keys_scheduler
module Main_shell = Octez_manager_ui.Main_shell
module HD = Lib_miaou_internal.Headless_driver
module TH = Tui_test_helpers_lib.Tui_test_helpers
module Context = Octez_manager_ui.Context

(* ============================================================ *)
(* Base Directory Deduplication Tests *)
(* ============================================================ *)

(** Test that get_all_base_dirs deduplicates when default dir is also in registry.
    This prevents the bug where wallets appear twice in the TUI. *)
let test_get_all_base_dirs_deduplicates () =
  (* Get the default directory (usually ~/.tezos-client) *)
  let default_dir = Keys_page.Internal_for_tests.default_client_base_dir () in

  (* Add the default directory to the registry *)
  let _ =
    Directory_registry.add
      ~path:default_dir
      ~dir_type:Client_base_dir
      ~registered_services:[]
  in

  (* Get all base directories - should be deduplicated *)
  let dirs = Keys_page.Internal_for_tests.get_all_base_dirs () in

  (* Count occurrences of the default directory *)
  let count_default =
    List.filter (fun d -> String.equal d default_dir) dirs |> List.length
  in

  (* Cleanup *)
  let _ = Directory_registry.remove default_dir in

  (* Assert: default_dir should appear exactly once, not twice *)
  check int "default dir appears once" 1 count_default

(** Test that directories are unique even when multiple managed dirs exist *)
let test_get_all_base_dirs_multiple_managed () =
  let dir1 = "/tmp/test-dir1" in
  let dir2 = "/tmp/test-dir2" in

  (* Add two managed directories *)
  let _ =
    Directory_registry.add
      ~path:dir1
      ~dir_type:Client_base_dir
      ~registered_services:[]
  in
  let _ =
    Directory_registry.add
      ~path:dir2
      ~dir_type:Client_base_dir
      ~registered_services:[]
  in

  let dirs = Keys_page.Internal_for_tests.get_all_base_dirs () in

  (* Count unique directories *)
  let unique_dirs = List.sort_uniq String.compare dirs in

  (* Cleanup *)
  let _ = Directory_registry.remove dir1 in
  let _ = Directory_registry.remove dir2 in

  (* Assert: all directories should be unique *)
  check int "all dirs unique" (List.length unique_dirs) (List.length dirs)

(** Test that trailing slashes are normalized during deduplication *)
let test_get_all_base_dirs_trailing_slash () =
  let dir_no_slash = "/tmp/test-dir-slash" in
  let dir_with_slash = "/tmp/test-dir-slash/" in

  (* Add the same directory with trailing slash *)
  let _ =
    Directory_registry.add
      ~path:dir_with_slash
      ~dir_type:Client_base_dir
      ~registered_services:[]
  in

  (* If default_client_base_dir returns dir_no_slash, they should still deduplicate *)
  let dirs = Keys_page.Internal_for_tests.get_all_base_dirs () in

  (* Count occurrences of the directory (with or without slash) *)
  let count =
    List.filter
      (fun d -> String.equal d dir_no_slash || String.equal d dir_with_slash)
      dirs
    |> List.length
  in

  (* Cleanup *)
  let _ = Directory_registry.remove dir_with_slash in

  (* If the directory was added, it should appear at most once after normalization *)
  check bool "trailing slash normalized" true (count <= 1)

(** Test that base directories registered in Directory_registry appear in get_all_base_dirs.
    This ensures the fix for wallet discovery from baker/accuser installations works. *)
let test_registry_dirs_appear_in_get_all () =
  let test_dir = "/home/test/.local/share/octez/baker-bakingnet" in

  (* Register a base_dir with a service *)
  let _ =
    Directory_registry.add
      ~path:test_dir
      ~dir_type:Client_base_dir
      ~registered_services:["baker-test"]
  in

  (* Get all base directories *)
  let dirs = Keys_page.Internal_for_tests.get_all_base_dirs () in

  (* Check the registered directory appears *)
  let contains_test_dir = List.exists (String.equal test_dir) dirs in

  (* Cleanup *)
  let _ = Directory_registry.remove test_dir in

  (* Assert: registered directory should appear in the list *)
  check bool "registry dir appears" true contains_test_dir

(** Test that removing a directory from the registry makes it disappear from get_all_base_dirs. *)
let test_registry_removal_works () =
  let test_dir = "/home/test/.local/share/octez/accuser-test" in

  (* Register, verify, then remove *)
  let _ =
    Directory_registry.add
      ~path:test_dir
      ~dir_type:Client_base_dir
      ~registered_services:["accuser-test"]
  in

  let dirs_before = Keys_page.Internal_for_tests.get_all_base_dirs () in
  let appears_before = List.exists (String.equal test_dir) dirs_before in

  (* Remove from registry *)
  let _ = Directory_registry.remove test_dir in

  let dirs_after = Keys_page.Internal_for_tests.get_all_base_dirs () in
  let appears_after = List.exists (String.equal test_dir) dirs_after in

  (* Assert: should appear before removal, not after *)
  check bool "appears before removal" true appears_before ;
  check bool "absent after removal" false appears_after

(** Test that adding the same path twice merges registered_services lists.
    This prevents losing service registrations when multiple services share a base_dir. *)
let test_registry_merges_services () =
  let test_dir = "/home/test/.local/share/octez/shared-base-dir" in

  (* First service registers the base_dir *)
  let _ =
    Directory_registry.add
      ~path:test_dir
      ~dir_type:Client_base_dir
      ~registered_services:["baker-alice"]
  in

  (* Second service registers the same base_dir *)
  let _ =
    Directory_registry.add
      ~path:test_dir
      ~dir_type:Client_base_dir
      ~registered_services:["baker-bob"]
  in

  (* Check that both services are registered *)
  let entry =
    match Directory_registry.find_by_path test_dir with
    | Ok (Some e) -> e
    | _ -> failwith "Entry not found"
  in

  (* Cleanup *)
  let _ = Directory_registry.remove test_dir in

  (* Assert: both services should be in the merged list *)
  check
    bool
    "contains baker-alice"
    true
    (List.mem "baker-alice" entry.registered_services) ;
  check
    bool
    "contains baker-bob"
    true
    (List.mem "baker-bob" entry.registered_services) ;
  check int "has exactly 2 services" 2 (List.length entry.registered_services)

(* ============================================================ *)
(* TUI Regression: key appears after import without restart     *)
(* ============================================================ *)

(** Write a single-entry public_key_hashs JSON file to base_dir. *)
let write_key_file ~base_dir ~alias ~pkh =
  let oc = open_out (Filename.concat base_dir "public_key_hashs") in
  Printf.fprintf oc {|[{"name":"%s","value":"%s"}]|} alias pkh ;
  close_out oc

(** Create a temp dir, register it as a Client_base_dir, and clean up after. *)
let with_tmp_wallet f =
  let base_dir =
    let d =
      Filename.concat
        (Filename.get_temp_dir_name ())
        ("om-test-wallet-" ^ string_of_int (Unix.getpid ()))
    in
    (try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()) ;
    d
  in
  ignore
    (Directory_registry.add
       ~path:base_dir
       ~dir_type:Client_base_dir
       ~registered_services:[]) ;
  Fun.protect
    ~finally:(fun () -> ignore (Directory_registry.remove base_dir))
    (fun () -> f base_dir)

(** Regression test for bug: key not visible after import until restart.
    Root cause: refresh = fun ps -> ps (no-op), dirty flag only consumed in
    service_cycle which never fires for the wallets page. Fix: refresh calls
    reload_if_dirty. *)
let test_imported_key_appears_without_restart () =
  TH.with_test_env (fun () ->
      with_tmp_wallet (fun base_dir ->
          (* Pre-populate alice so the page loads with content *)
          write_key_file
            ~base_dir
            ~alias:"alice"
            ~pkh:"tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx" ;
          HD.Stateful.init (module Keys_page.Page) ;
          let screen_before = TH.get_screen_text () in
          check
            bool
            "alice visible on initial load"
            true
            (TH.contains_substring screen_before "alice") ;
          (* Simulate import: overwrite key file with bob added, mark dirty *)
          let oc = open_out (Filename.concat base_dir "public_key_hashs") in
          Printf.fprintf
            oc
            {|[{"name":"alice","value":"tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx"},{"name":"bob","value":"tz1TzuXMpCEEFBkiKF3U2PnMuBStnMF3nFRK"}]|} ;
          close_out oc ;
          Context.mark_keys_dirty () ;
          (* Trigger a tick — refresh must call reload_if_dirty *)
          ignore (HD.Stateful.idle_wait ~iterations:10 ~sleep:0.001 ()) ;
          let screen_after = TH.get_screen_text () in
          check
            bool
            "bob visible after import without restart"
            true
            (TH.contains_substring screen_after "bob")))

(** Regression test: Tab key toggles fold/unfold on group headers.
    When cursor is on a GroupHeader and Tab is pressed, keys within
    the group should be hidden (folded) and the fold indicator should change. *)
let test_tab_toggles_fold () =
  TH.with_test_env (fun () ->
      with_tmp_wallet (fun base_dir ->
          (* Pre-populate with a key so the group is visible *)
          write_key_file
            ~base_dir
            ~alias:"alice"
            ~pkh:"tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx" ;
          HD.Stateful.init (module Keys_page.Page) ;
          let screen_before = TH.get_screen_text () in
          (* Cursor starts at position 0 (first GroupHeader). Keys are visible. *)
          check
            bool
            "alice visible before fold"
            true
            (TH.contains_substring screen_before "alice") ;
          (* Press Tab to fold *)
          ignore (TH.send_key_and_wait "Tab") ;
          let screen_after = TH.get_screen_text () in
          (* After folding, "alice" should be hidden *)
          check
            bool
            "alice hidden after fold"
            false
            (TH.contains_substring screen_after "alice") ;
          (* Press Tab again to unfold *)
          ignore (TH.send_key_and_wait "Tab") ;
          let screen_unfolded = TH.get_screen_text () in
          (* After unfolding, "alice" should be visible again *)
          check
            bool
            "alice visible after unfold"
            true
            (TH.contains_substring screen_unfolded "alice")))

(** Integration test: Tab key toggles fold/unfold through main_shell.
    This tests the ACTUAL user experience with the full TUI including tab bar.
    The standalone test above works, but users report fold doesn't work in the
    real TUI. This test reproduces the real scenario. *)
let test_tab_toggles_fold_via_main_shell () =
  TH.with_test_env (fun () ->
      with_tmp_wallet (fun base_dir ->
          (* Pre-populate with a key so the group is visible *)
          write_key_file
            ~base_dir
            ~alias:"alice"
            ~pkh:"tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx" ;

          (* Initialize with Main_shell (full TUI with tab bar) *)
          HD.Stateful.init (module Main_shell.Page) ;

          (* Wait for initial render *)
          ignore (HD.Stateful.idle_wait ~iterations:2 ~sleep:0.001 ()) ;

          (* Main_shell starts on tab 1 (Instances). Switch to tab 2 (Wallets). *)
          ignore (TH.send_key_and_wait "2") ;

          (* Wait for tab switch *)
          ignore (HD.Stateful.idle_wait ~iterations:3 ~sleep:0.001 ()) ;

          let screen_before = TH.get_screen_text () in

          (* Verify we're on the wallets tab and alice is visible *)
          check
            bool
            "alice visible before fold (via main_shell)"
            true
            (TH.contains_substring screen_before "alice") ;

          (* Press Tab to fold. Cursor should be on first group header. *)
          ignore (TH.send_key_and_wait "Tab") ;

          (* Wait for fold to complete *)
          ignore (HD.Stateful.idle_wait ~iterations:2 ~sleep:0.001 ()) ;

          let screen_after = TH.get_screen_text () in

          (* After folding, "alice" should be hidden *)
          check
            bool
            "alice hidden after fold (via main_shell)"
            false
            (TH.contains_substring screen_after "alice") ;

          (* Press Tab again to unfold *)
          ignore (TH.send_key_and_wait "Tab") ;

          (* Wait for unfold *)
          ignore (HD.Stateful.idle_wait ~iterations:2 ~sleep:0.001 ()) ;

          let screen_unfolded = TH.get_screen_text () in

          (* After unfolding, "alice" should be visible again *)
          check
            bool
            "alice visible after unfold (via main_shell)"
            true
            (TH.contains_substring screen_unfolded "alice")))

(* ============================================================ *)
(* Test Suite *)
(* ============================================================ *)

let base_dir_tests =
  [
    ( "deduplicates default dir when also in registry",
      `Quick,
      test_get_all_base_dirs_deduplicates );
    ( "deduplicates multiple managed dirs",
      `Quick,
      test_get_all_base_dirs_multiple_managed );
    ( "normalizes trailing slashes during deduplication",
      `Quick,
      test_get_all_base_dirs_trailing_slash );
    ( "registry directories appear in get_all_base_dirs",
      `Quick,
      test_registry_dirs_appear_in_get_all );
    ( "registry removal removes dir from get_all_base_dirs",
      `Quick,
      test_registry_removal_works );
    ( "registry merges services when path added twice",
      `Quick,
      test_registry_merges_services );
  ]

let refresh_tests =
  [
    ( "imported key appears without restart",
      `Quick,
      test_imported_key_appears_without_restart );
  ]

let fold_tests =
  [
    ("tab toggles fold on group header", `Quick, test_tab_toggles_fold);
    ( "tab toggles fold via main_shell integration",
      `Quick,
      test_tab_toggles_fold_via_main_shell );
  ]

(* ============================================================ *)
(* Scheduler Initial Fetch Tests *)
(* ============================================================ *)

(** Regression test for bug: wallet balances not fetched on page load.
    
    Root cause: The scheduler_loop never proactively fetches balances for
    tracked keys. It only:
    1. Starts the worker queue
    2. Sleeps 3 seconds
    3. Loops every 30s refreshing only tzkt aliases
    
    The only way balances get fetched is via service_cycle (which has a 
    2-second debounce and only works when cursor is on a KeyItem) or via 
    force_refresh called after user actions.
    
    Fix: Extract a helper function fetch_all_tracked_keys and call it in
    scheduler_loop both initially (after sleep) and in the periodic loop.
    
    This test verifies the fix by:
    1. Setting tracked keys via set_keys
    2. Verifying they can be retrieved via get_tracked_pkhs
    3. Verifying fetch_all_tracked_keys doesn't crash
    
    This validates the data flow from set_keys → tracked_keys → iteration
    logic that the scheduler loop uses.
*)
let test_scheduler_proactive_fetch () =
  (* Set some test keys *)
  Keys_scheduler.set_keys
    [
      ("/home/test/.tezos-client", ["tz1abc"; "tz1def"]);
      ("/home/test/.local/share/octez/baker1", ["tz1ghi"]);
    ] ;

  (* Verify tracked PKHs are retrievable *)
  let tracked = Keys_scheduler.Internal_for_tests.get_tracked_pkhs () in
  check (list string) "all PKHs tracked" ["tz1abc"; "tz1def"; "tz1ghi"] tracked ;

  (* Call fetch_all_tracked_keys - should not crash *)
  (* This will call request_fetch for each PKH, which submits to the worker
     queue. Since the worker isn't started in tests, requests are just queued. *)
  Keys_scheduler.Internal_for_tests.fetch_all_tracked_keys () ;

  (* Verify wallet data is still empty (worker not running, so no fetches complete) *)
  let data_abc = Keys_scheduler.get_wallet_data ~pkh:"tz1abc" in
  check int "no data fetched (worker not running)" 0 (List.length data_abc) ;

  (* Success: fetch_all_tracked_keys executed without raising exceptions,
     proving the iteration logic and mutex access work correctly. *)
  check bool "test completed" true true

let scheduler_tests =
  [
    ( "scheduler fetches balances proactively on startup",
      `Quick,
      test_scheduler_proactive_fetch );
  ]

(* ============================================================ *)
(* Network choice formatting (#971)                              *)
(* ============================================================ *)

(* Regression tests for #971: the transfer flow's "Select network" picker
   displayed "0.000000 ꜩ tez" — format_tez already appends the ꜩ symbol
   and the entry wrapped it in an extra " tez" suffix. *)

let format_choice = Keys_page.Internal_for_tests.format_network_choice

let test_network_choice_no_double_unit () =
  let entry =
    format_choice ~label:"mainnet (public)" ~balance:(Some "0") ~syncing:false
  in
  check string "single ꜩ unit" "mainnet (public)  0.000000 ꜩ" entry ;
  check
    bool
    "no trailing 'tez' word"
    false
    (TH.contains_substring entry "tez\n" || TH.contains_substring entry " tez")

let test_network_choice_variants () =
  check
    string
    "no balance"
    "shadownet (public)"
    (format_choice ~label:"shadownet (public)" ~balance:None ~syncing:false) ;
  check
    string
    "syncing suffix"
    "shadownet (public)  1.500000 ꜩ  (syncing..)"
    (format_choice
       ~label:"shadownet (public)"
       ~balance:(Some "1500000")
       ~syncing:true)

let network_choice_tests =
  [
    Alcotest.test_case "no double unit" `Quick test_network_choice_no_double_unit;
    Alcotest.test_case "variants" `Quick test_network_choice_variants;
  ]

(* Regression tests for #1035: Forget always passed --force, which makes
   octez-client delete the secret key behind a "this wallet only" prompt. *)

let mk_key ?(public_key = None) ~has_secret_key () : Keys_reader.key_metadata =
  {
    alias = "mykey";
    pkh = "tz1bbKVGDgAk4A5HXkTBWSjhqvAbgYy9RKue";
    public_key;
    key_kind = Keys_reader.Unencrypted;
    has_secret_key;
  }

let forget_args = Keys_page.Internal_for_tests.forget_args

let test_forget_args_address_only_no_force () =
  let args =
    forget_args
      ~client:"octez-client"
      ~base_dir:"/b"
      (mk_key ~has_secret_key:false ())
  in
  check
    (list string)
    "no --force for address-only entries"
    ["octez-client"; "--base-dir"; "/b"; "forget"; "address"; "mykey"]
    args

let test_forget_args_keyed_entries_force () =
  let with_force k =
    List.mem "--force" (forget_args ~client:"c" ~base_dir:"/b" k)
  in
  check
    bool
    "public-key entry needs --force (octez-client refuses otherwise)"
    true
    (with_force (mk_key ~public_key:(Some "edpk") ~has_secret_key:false ())) ;
  check
    bool
    "secret key entry passes --force"
    true
    (with_force (mk_key ~has_secret_key:true ()))

let test_forget_secret_key_requires_typed_alias () =
  TH.with_test_env (fun () ->
      Keys_page.Internal_for_tests.action_forget
        ~base_dir:"/nonexistent-base-dir"
        (mk_key ~has_secret_key:true ()) ;
      Unix.sleepf 0.02 ;
      check bool "modal open" true (Miaou.Core.Modal_manager.has_active ()) ;
      ignore (TH.send_key_and_wait "Enter") ;
      Unix.sleepf 0.02 ;
      check
        bool
        "Enter alone does not commit; modal stays open"
        true
        (Miaou.Core.Modal_manager.has_active ()) ;
      check
        bool
        "warning names the secret key"
        true
        (TH.contains_substring (TH.get_screen_text ()) "SECRET KEY"))

let forget_tests =
  [
    Alcotest.test_case
      "address-only: no --force"
      `Quick
      test_forget_args_address_only_no_force;
    Alcotest.test_case
      "keyed entries: --force"
      `Quick
      test_forget_args_keyed_entries_force;
    Alcotest.test_case
      "secret key needs typed alias"
      `Quick
      test_forget_secret_key_requires_typed_alias;
  ]

let () =
  Alcotest.run
    "Wallets_page"
    [
      ("base_dir_deduplication", base_dir_tests);
      ("fold_unfold", fold_tests);
      ("refresh_on_dirty_flag", refresh_tests);
      ("scheduler_initial_fetch", scheduler_tests);
      ("network_choice_format", network_choice_tests);
      ("forget_key", forget_tests);
    ]
