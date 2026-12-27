(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

(** Headless regression tests for sandbox wording and network display. *)

module HD = Lib_miaou_internal.Headless_driver
module TH = Tui_test_helpers_lib.Tui_test_helpers
module Sandbox_form = Octez_manager_ui.Sandbox_create_form
module Node_form = Octez_manager_ui.Install_node_form_v3

let write_executable name contents =
  let path = Filename.concat !TH.test_root name in
  Out_channel.with_open_text path (fun out ->
      Out_channel.output_string out contents) ;
  Unix.chmod path 0o700

let network_url = "https://example.test/testnet"

let with_forms f =
  TH.with_test_env (fun () ->
      HD.set_size 40 140 ;
      write_executable "octez-node" "#!/bin/sh\nexit 0\n" ;
      write_executable
        "curl"
        (Printf.sprintf
           {|#!/bin/sh
printf '%%s\n' '[{"slug":"testnet","human_name":"QA Testnet","network_url":"%s"}]'
|}
           network_url) ;
      let path = Option.value ~default:"" (Sys.getenv_opt "PATH") in
      Unix.putenv "PATH" (!TH.test_root ^ ":" ^ path) ;
      Fun.protect ~finally:(fun () -> Unix.putenv "PATH" path) f)

let send key = ignore (TH.send_key_and_wait key)

let assert_screen_excludes text =
  Alcotest.check
    Alcotest.bool
    ("screen excludes " ^ text)
    false
    (TH.contains_substring (TH.get_screen_text ()) text)

let test_creation_wording () =
  with_forms (fun () ->
      HD.Stateful.init (module Sandbox_form.Page) ;
      TH.assert_screen_contains "Create Sandbox" ;
      TH.assert_screen_contains "Confirm & Create" ;
      TH.assert_screen_contains "ready to create the sandbox!" ;
      assert_screen_excludes "Confirm & Install" ;
      TH.navigate_down 10 ;
      TH.assert_screen_contains "Press Enter to create the sandbox")

let test_network_display () =
  with_forms (fun () ->
      HD.Stateful.init (module Sandbox_form.Page) ;
      TH.assert_screen_contains "Shadownet" ;
      assert_screen_excludes "https://teztnets.com/shadownet" ;
      send "Enter" ;
      TH.assert_screen_contains "QA Testnet" ;
      send "Enter" ;
      TH.assert_screen_contains "QA Testnet" ;
      assert_screen_excludes network_url ;
      send "Enter" ;
      send "Down" ;
      send "Enter" ;
      TH.assert_screen_contains "Network URL" ;
      TH.assert_screen_contains network_url ;
      send "End" ;
      for _ = 1 to String.length network_url do
        send "Backspace"
      done ;
      let custom_url = "https://example.test/custom" in
      TH.type_and_confirm custom_url ;
      TH.assert_screen_contains custom_url ;
      assert_screen_excludes "QA Testnet")

let test_node_wording () =
  with_forms (fun () ->
      HD.Stateful.init (module Node_form.Page) ;
      TH.assert_screen_contains "Install Node" ;
      TH.assert_screen_contains "Confirm & Install" ;
      TH.assert_screen_contains "ready to install!" ;
      assert_screen_excludes "Confirm & Create")

let () =
  Alcotest.run
    "Sandbox creation form"
    [
      ( "confirmation",
        [
          Alcotest.test_case "sandbox wording" `Quick test_creation_wording;
          Alcotest.test_case "node defaults" `Quick test_node_wording;
        ] );
      ( "network",
        [Alcotest.test_case "selected and custom" `Quick test_network_display]
      );
    ]
