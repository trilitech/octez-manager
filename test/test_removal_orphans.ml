(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

(** Regression tests for [Removal.find_orphan_directories]: a registered
    baker's base dir and an active instance's logs must never be orphans. All
    paths live in a temp dir. *)

open Alcotest
open Octez_manager_lib

let ok_or_fail = function Ok x -> x | Error (`Msg e) -> fail e

let mkdir_p dir =
  let rec go d =
    if not (Sys.file_exists d) then (
      go (Filename.dirname d) ;
      Unix.mkdir d 0o755)
  in
  go dir

let touch path =
  mkdir_p (Filename.dirname path) ;
  close_out (open_out path)

let with_sandbox f =
  let root = Filename.temp_file "octez-removal-test-" "" in
  Unix.unlink root ;
  mkdir_p root ;
  let bin = Filename.concat root "bin" in
  mkdir_p bin ;
  let stub = Filename.concat bin "systemctl" in
  let oc = open_out stub in
  output_string oc "#!/bin/sh\nexit 0\n" ;
  close_out oc ;
  Unix.chmod stub 0o755 ;
  let saved = Sys.getenv_opt "PATH" in
  Unix.putenv "XDG_CONFIG_HOME" (Filename.concat root "config") ;
  Unix.putenv "XDG_DATA_HOME" (Filename.concat root "data") ;
  Unix.putenv "XDG_STATE_HOME" (Filename.concat root "state") ;
  Unix.putenv "PATH" (bin ^ ":" ^ Option.value saved ~default:"/usr/bin:/bin") ;
  Fun.protect
    ~finally:(fun () ->
      Option.iter (Unix.putenv "PATH") saved ;
      ignore (Sys.command ("rm -rf " ^ Filename.quote root)))
    (fun () -> f root)

let make_service ~instance ~role ~data_dir =
  Service.make
    ~instance
    ~role
    ~network:"mainnet"
    ~history_mode:History_mode.Rolling
    ~data_dir
    ~rpc_addr:(Rpc_addr.of_string "127.0.0.1:8732")
    ~net_addr:"0.0.0.0:9732"
    ~service_user:"octez"
    ~app_bin_dir:"/usr/bin"
    ~logging_mode:Logging_mode.Journald
    ()

let register svc = ok_or_fail (Service_registry.write svc)

let test_orphans_spare_registered_baker () =
  with_sandbox (fun root ->
      let data = Filename.concat root "data/octez" in
      let node_dir = Filename.concat data "mynode" in
      let baker_base = Filename.concat data "baker-mybaker" in
      let orphan = Filename.concat data "leftover" in
      let logs = Filename.concat root "state/octez/logs" in
      let node_log = Filename.concat logs "octez-node-mynode.log" in
      let baker_log = Filename.concat logs "octez-baker-mybaker.log" in
      let stale_log = Filename.concat logs "octez-node-gone.log" in
      mkdir_p node_dir ;
      touch (Filename.concat baker_base "secret_keys") ;
      mkdir_p orphan ;
      List.iter touch [node_log; baker_log; stale_log] ;
      register (make_service ~instance:"mynode" ~role:"node" ~data_dir:node_dir) ;
      register
        (make_service ~instance:"mybaker" ~role:"baker" ~data_dir:node_dir) ;
      ok_or_fail
        (Node_env.write_pairs
           ~inst:"mybaker"
           [("OCTEZ_BAKER_BASE_DIR", baker_base)]) ;
      let dirs, files = ok_or_fail (Removal.find_orphan_directories ()) in
      check (list string) "only the leftover dir is an orphan" [orphan] dirs ;
      check
        (list string)
        "only the unregistered log is an orphan"
        [stale_log]
        files)

let test_orphans_spare_directory_registry () =
  with_sandbox (fun root ->
      let data = Filename.concat root "data/octez" in
      let wallet = Filename.concat data "shared-wallet" in
      mkdir_p wallet ;
      mkdir_p (Paths.registry_root ()) ;
      ok_or_fail
        (Directory_registry.add
           ~path:wallet
           ~dir_type:Directory_registry.Client_base_dir
           ~registered_services:[]) ;
      let dirs, _ = ok_or_fail (Removal.find_orphan_directories ()) in
      check (list string) "registry dir is not an orphan" [] dirs)

let () =
  run
    "Removal orphans"
    [
      ( "removal",
        [
          test_case
            "orphans spare registered baker base dir and logs"
            `Quick
            test_orphans_spare_registered_baker;
          test_case
            "orphans spare Directory_registry paths"
            `Quick
            test_orphans_spare_directory_registry;
        ] );
    ]
