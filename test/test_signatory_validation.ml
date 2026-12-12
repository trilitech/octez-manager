(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

open Octez_manager_lib

let test_valid_public_key_hashes () =
  let valid_keys =
    [
      "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb";
      "tz2TSvNTh2epDMhZHrw73nV9piBX7kLZ9K9m";
      "tz3VEZ4k6a4Wx42iyev6i2aVAptTRLEAivNN";
      "tz4HQ91B7jVojQDZKvApqMfsfPnkqzfG3zPp";
    ]
  in
  List.iter
    (fun key ->
      match Signatory_validation.validate_public_key_hash key with
      | Ok () -> ()
      | Error (`Msg msg) ->
          Alcotest.failf "Expected %s to be valid but got error: %s" key msg)
    valid_keys

let test_invalid_public_key_hashes () =
  let invalid_keys =
    [
      ("", "Empty string");
      ("tz1", "Too short");
      ("tz5VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb", "Invalid prefix");
      ("tx1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb", "Wrong prefix");
      ("tz1short", "Too short hash");
    ]
  in
  List.iter
    (fun (key, description) ->
      match Signatory_validation.validate_public_key_hash key with
      | Ok () -> Alcotest.failf "%s: Expected %s to be invalid" description key
      | Error (`Msg _) -> ())
    invalid_keys

let test_valid_authorized_keys () =
  let keys =
    [
      {
        Installer_types.pkh = "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb";
        permissions = Signatory_config.all_operations;
      };
      {
        Installer_types.pkh = "tz2TSvNTh2epDMhZHrw73nV9piBX7kLZ9K9m";
        permissions = Signatory_config.all_operations;
      };
    ]
  in
  match Signatory_validation.validate_authorized_keys keys with
  | Ok () -> ()
  | Error (`Msg msg) ->
      Alcotest.failf "Expected valid authorized keys but got error: %s" msg

let test_empty_authorized_keys () =
  match Signatory_validation.validate_authorized_keys [] with
  | Ok () -> Alcotest.fail "Expected error for empty authorized keys"
  | Error (`Msg msg) ->
      Alcotest.(check string)
        "Error message"
        "At least one authorized key is required"
        msg

let test_authorized_keys_with_invalid () =
  let keys =
    [
      {
        Installer_types.pkh = "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb";
        permissions = Signatory_config.all_operations;
      };
      {Installer_types.pkh = "invalid_key"; permissions = []};
    ]
  in
  match Signatory_validation.validate_authorized_keys keys with
  | Ok () -> Alcotest.fail "Expected error for invalid key in list"
  | Error (`Msg _) -> ()

let test_valid_http_addresses () =
  let addresses =
    [
      ("127.0.0.1:6732", "Localhost IPv4");
      ("0.0.0.0:8080", "Any address");
      ("192.168.1.100:9000", "Private network");
      ("signatory.example.com:6732", "Domain name");
      ("[::1]:6732", "Bracketed IPv6 loopback");
      ("[fe80::1%eth0]:6732", "Bracketed IPv6 with zone id");
    ]
  in
  List.iter
    (fun (addr, description) ->
      match
        Signatory_validation.validate_http_address ~addr ~name:"test address"
      with
      | Ok () -> ()
      | Error (`Msg msg) ->
          Alcotest.failf
            "%s: Expected %s to be valid but got error: %s"
            description
            addr
            msg)
    addresses

let test_invalid_http_addresses () =
  let addresses =
    [
      ("localhost", "Missing port");
      (":6732", "Missing host");
      ("127.0.0.1:0", "Port too low");
      ("127.0.0.1:65536", "Port too high");
      ("127.0.0.1:abc", "Invalid port");
      ("127.0.0.1:6732:extra", "Too many colons");
      ("fe80::1:9732", "Bare IPv6 with port (ambiguous, must be bracketed)");
    ]
  in
  List.iter
    (fun (addr, description) ->
      match
        Signatory_validation.validate_http_address ~addr ~name:"test address"
      with
      | Ok () -> Alcotest.failf "%s: Expected %s to be invalid" description addr
      | Error (`Msg _) -> ())
    addresses

let test_bare_ipv6_error_message_is_actionable () =
  match
    Signatory_validation.validate_http_address
      ~addr:"fe80::1:9732"
      ~name:"address"
  with
  | Ok () -> Alcotest.fail "Expected bare IPv6 address to be rejected"
  | Error (`Msg msg) ->
      let contains_substring ~needle haystack =
        let hlen = String.length haystack and nlen = String.length needle in
        let rec loop i =
          if i + nlen > hlen then false
          else if String.equal (String.sub haystack i nlen) needle then true
          else loop (i + 1)
        in
        loop 0
      in
      Alcotest.(check bool)
        "error message mentions bracketing"
        true
        (contains_substring ~needle:"bracketed" msg)

let test_valid_backends () =
  let backends =
    [
      Installer_types.File "/path/to/keys";
      Installer_types.YubiHSM {connector_url = "http://localhost:12345"};
      Installer_types.Azure_KMS {vault_name = "my-vault"; tenant_id = "tenant"};
      Installer_types.AWS_KMS {region = "us-east-1"};
      Installer_types.GCP_KMS {project_id = "my-project"; location = "global"};
      Installer_types.Vault {address = "http://vault:8200"; role = "signer"};
    ]
  in
  List.iter
    (fun backend ->
      match Signatory_validation.validate_backend backend with
      | Ok () -> ()
      | Error (`Msg msg) ->
          Alcotest.failf "Expected backend to be valid but got error: %s" msg)
    backends

let test_invalid_backends () =
  let backends =
    [
      (Installer_types.File "", "Empty file path");
      (Installer_types.YubiHSM {connector_url = ""}, "Empty YubiHSM URL");
      ( Installer_types.Azure_KMS {vault_name = ""; tenant_id = "tenant"},
        "Empty vault name" );
      ( Installer_types.Azure_KMS {vault_name = "vault"; tenant_id = ""},
        "Empty tenant ID" );
      (Installer_types.AWS_KMS {region = ""}, "Empty AWS region");
      ( Installer_types.GCP_KMS {project_id = ""; location = "global"},
        "Empty project ID" );
      ( Installer_types.GCP_KMS {project_id = "project"; location = ""},
        "Empty location" );
      ( Installer_types.Vault {address = ""; role = "signer"},
        "Empty Vault address" );
      (Installer_types.Vault {address = "http://vault"; role = ""}, "Empty role");
    ]
  in
  List.iter
    (fun (backend, description) ->
      match Signatory_validation.validate_backend backend with
      | Ok () -> Alcotest.failf "%s: Expected backend to be invalid" description
      | Error (`Msg _) -> ())
    backends

let test_valid_watermarks () =
  let watermarks =
    [
      Installer_types.Memory;
      Installer_types.File_watermark "/path/to/watermark.json";
      Installer_types.AWS_DynamoDB
        {table_name = "watermarks"; region = "us-east-1"};
      Installer_types.GCP_Firestore
        {project_id = "my-project"; collection = "watermarks"};
    ]
  in
  List.iter
    (fun watermark ->
      match Signatory_validation.validate_watermark watermark with
      | Ok () -> ()
      | Error (`Msg msg) ->
          Alcotest.failf "Expected watermark to be valid but got error: %s" msg)
    watermarks

let test_invalid_watermarks () =
  let watermarks =
    [
      (Installer_types.File_watermark "", "Empty file path");
      ( Installer_types.AWS_DynamoDB {table_name = ""; region = "us-east-1"},
        "Empty table name" );
      ( Installer_types.AWS_DynamoDB {table_name = "table"; region = ""},
        "Empty region" );
      ( Installer_types.GCP_Firestore {project_id = ""; collection = "coll"},
        "Empty project ID" );
      ( Installer_types.GCP_Firestore {project_id = "proj"; collection = ""},
        "Empty collection" );
    ]
  in
  List.iter
    (fun (watermark, description) ->
      match Signatory_validation.validate_watermark watermark with
      | Ok () ->
          Alcotest.failf "%s: Expected watermark to be invalid" description
      | Error (`Msg _) -> ())
    watermarks

let test_valid_request () =
  let req : Installer_types.signatory_request =
    {
      instance = "test-signatory";
      backend = Installer_types.File "/keys";
      authorized_keys =
        [
          {
            pkh = "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb";
            permissions = Signatory_config.all_operations;
          };
        ];
      address = "127.0.0.1:6732";
      metrics_address = "";
      (* Metrics are optional *)
      watermark = Installer_types.Memory;
      service_user = "tezos";
      app_bin_dir = "/usr/local/bin";
      bin_source = None;
      logging_mode = Logging_mode.Journald;
      auto_enable = true;
      preserve_data = false;
    }
  in
  match Signatory_validation.validate_request req with
  | Ok () -> ()
  | Error (`Msg msg) ->
      Alcotest.failf "Expected request to be valid but got error: %s" msg

(** Test that watermark YAML generation produces correct format for ECAD Labs signatory.
    
    The signatory binary expects:
    - "driver:" instead of "type:"
    - For file backend: path nested under "config:" section
    
    See https://github.com/ecadlabs/signatory/blob/main/pkg/config/config.go *)
let test_watermark_yaml_memory () =
  let yaml =
    Signatory.Internal_for_tests.generate_watermark_section
      "/data"
      Installer_types.Memory
  in
  Alcotest.(check string)
    "Memory watermark YAML"
    "watermark:\n  driver: mem\n"
    yaml

let test_watermark_yaml_file_explicit_path () =
  let yaml =
    Signatory.Internal_for_tests.generate_watermark_section
      "/data"
      (Installer_types.File_watermark "/custom/watermark.json")
  in
  Alcotest.(check string)
    "File watermark YAML with explicit path"
    "watermark:\n  driver: file\n  config:\n    path: /custom/watermark.json\n"
    yaml

let test_watermark_yaml_file_default_path () =
  let yaml =
    Signatory.Internal_for_tests.generate_watermark_section
      "/data"
      (Installer_types.File_watermark "")
  in
  Alcotest.(check string)
    "File watermark YAML with default path"
    "watermark:\n  driver: file\n  config:\n    path: /data/watermark.json\n"
    yaml

(* Edit-save regression (#1029): the edit form must prefill address, metrics
   address and watermark from the saved signatory.yaml, and "generic" must
   survive read-back. *)
let with_saved_config ~address ~metrics_address ~watermark ~permissions f =
  let dir = Filename.temp_dir "octez-sig-test" "" in
  Unix.putenv "XDG_DATA_HOME" dir ;
  let instance = "sigtest" in
  let data_dir = Signatory.signatory_data_dir instance in
  let rec mkdir_p d =
    if not (Sys.file_exists d) then (
      mkdir_p (Filename.dirname d) ;
      Unix.mkdir d 0o755)
  in
  mkdir_p data_dir ;
  let yaml =
    Signatory.Internal_for_tests.generate_signatory_yaml
      ~address
      ~metrics_address
      ~authorized_keys:
        [
          {
            Installer_types.pkh = "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb";
            permissions;
          };
        ]
      ~keys_path:(Filename.concat data_dir "keys")
      ~data_dir
      ~watermark
  in
  let oc = open_out (Signatory.signatory_config_path instance) in
  output_string oc yaml ;
  close_out oc ;
  f instance

let test_edit_settings_roundtrip () =
  let wm = Installer_types.File_watermark "/var/lib/sig/watermark.json" in
  with_saved_config
    ~address:"0.0.0.0:6732"
    ~metrics_address:"0.0.0.0:9583"
    ~watermark:wm
    ~permissions:[Installer_types.Block]
  @@ fun instance ->
  let s =
    Signatory.edit_settings ~instance ~fallback_address:"127.0.0.1:6732"
  in
  Alcotest.(check string) "address" "0.0.0.0:6732" s.Signatory.es_address ;
  Alcotest.(check string)
    "metrics"
    "0.0.0.0:9583"
    s.Signatory.es_metrics_address ;
  Alcotest.(check bool)
    "file watermark kept"
    true
    (s.Signatory.es_watermark = wm)

let test_edit_settings_memory_watermark () =
  with_saved_config
    ~address:"127.0.0.1:6732"
    ~metrics_address:""
    ~watermark:Installer_types.Memory
    ~permissions:[Installer_types.Block]
  @@ fun instance ->
  let s =
    Signatory.edit_settings ~instance ~fallback_address:"127.0.0.1:6732"
  in
  Alcotest.(check string) "no metrics" "" s.Signatory.es_metrics_address ;
  Alcotest.(check bool)
    "memory kept"
    true
    (s.Signatory.es_watermark = Installer_types.Memory)

let test_edit_settings_missing_config_stays_persistent () =
  let dir = Filename.temp_dir "octez-sig-test" "" in
  Unix.putenv "XDG_DATA_HOME" dir ;
  let s =
    Signatory.edit_settings ~instance:"nope" ~fallback_address:"10.0.0.1:6732"
  in
  Alcotest.(check string) "fallback addr" "10.0.0.1:6732" s.Signatory.es_address ;
  match s.Signatory.es_watermark with
  | Installer_types.File_watermark _ -> ()
  | _ -> Alcotest.fail "missing config must not downgrade to memory watermark"

let test_generic_permission_survives_readback () =
  with_saved_config
    ~address:"127.0.0.1:6732"
    ~metrics_address:""
    ~watermark:Installer_types.Memory
    ~permissions:Installer_types.[Block; Attestation; Generic]
  @@ fun instance ->
  match Signatory_config.get_authorized_keys ~instance with
  | Ok [k] ->
      Alcotest.(check bool)
        "generic present"
        true
        (List.mem "generic" k.Signatory_config.allows)
  | _ -> Alcotest.fail "expected one authorized key"

let () =
  let open Alcotest in
  run
    "Signatory Validation"
    [
      ( "Public Key Hashes",
        [
          test_case "valid key hashes" `Quick test_valid_public_key_hashes;
          test_case "invalid key hashes" `Quick test_invalid_public_key_hashes;
        ] );
      ( "Authorized Keys",
        [
          test_case "valid authorized keys" `Quick test_valid_authorized_keys;
          test_case "empty authorized keys" `Quick test_empty_authorized_keys;
          test_case
            "authorized keys with invalid"
            `Quick
            test_authorized_keys_with_invalid;
        ] );
      ( "HTTP Addresses",
        [
          test_case "valid HTTP addresses" `Quick test_valid_http_addresses;
          test_case "invalid HTTP addresses" `Quick test_invalid_http_addresses;
          test_case
            "bare IPv6 error message is actionable"
            `Quick
            test_bare_ipv6_error_message_is_actionable;
        ] );
      ( "Backends",
        [
          test_case "valid backends" `Quick test_valid_backends;
          test_case "invalid backends" `Quick test_invalid_backends;
        ] );
      ( "Watermarks",
        [
          test_case "valid watermarks" `Quick test_valid_watermarks;
          test_case "invalid watermarks" `Quick test_invalid_watermarks;
        ] );
      ("Requests", [test_case "valid request" `Quick test_valid_request]);
      ( "Edit settings",
        [
          test_case "round trip" `Quick test_edit_settings_roundtrip;
          test_case
            "memory watermark"
            `Quick
            test_edit_settings_memory_watermark;
          test_case
            "missing config stays persistent"
            `Quick
            test_edit_settings_missing_config_stays_persistent;
          test_case
            "generic survives read-back"
            `Quick
            test_generic_permission_survives_readback;
        ] );
      ( "Watermark YAML Generation",
        [
          test_case "memory watermark YAML" `Quick test_watermark_yaml_memory;
          test_case
            "file watermark YAML with explicit path"
            `Quick
            test_watermark_yaml_file_explicit_path;
          test_case
            "file watermark YAML with default path"
            `Quick
            test_watermark_yaml_file_default_path;
        ] );
    ]
