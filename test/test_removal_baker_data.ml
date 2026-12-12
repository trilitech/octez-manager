(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

(** Regression tests for [Removal.remove_service]: removing a baker/accuser
    must never delete the node's data dir. All paths live in a temp dir and
    [systemctl] is replaced by a no-op stub. *)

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

let test_remove_baker_keeps_unmanaged_node_dir () =
  with_sandbox (fun root ->
      let ext_node = Filename.concat root "external-node" in
      touch (Filename.concat ext_node "context/data") ;
      register
        (make_service ~instance:"extbaker" ~role:"baker" ~data_dir:ext_node) ;
      ok_or_fail
        (Removal.remove_service
           ~quiet:true
           ~delete_data_dir:true
           ~instance:"extbaker"
           ()) ;
      check
        bool
        "unmanaged node data dir survives baker removal"
        true
        (Sys.file_exists (Filename.concat ext_node "context/data")) ;
      check
        bool
        "baker is unregistered"
        true
        (ok_or_fail (Service_registry.find ~instance:"extbaker") = None))

let test_remove_node_still_deletes_own_dir () =
  with_sandbox (fun root ->
      let node_dir = Filename.concat root "data/octez/solo" in
      touch (Filename.concat node_dir "context/data") ;
      register (make_service ~instance:"solo" ~role:"node" ~data_dir:node_dir) ;
      ok_or_fail
        (Removal.remove_service
           ~quiet:true
           ~delete_data_dir:true
           ~instance:"solo"
           ()) ;
      check bool "node dir deleted" false (Sys.file_exists node_dir))

let () =
  run
    "Removal baker data dir"
    [
      ( "removal",
        [
          test_case
            "removing a baker keeps an unmanaged node's data dir"
            `Quick
            test_remove_baker_keeps_unmanaged_node_dir;
          test_case
            "removing a node still deletes its own data dir"
            `Quick
            test_remove_node_still_deletes_own_dir;
        ] );
    ]
