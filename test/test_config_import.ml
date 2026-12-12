(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2026 Nomadic Labs <contact@nomadic-labs.com>                 *)
(*                                                                            *)
(******************************************************************************)

open Octez_manager_rewards

let baker_pkh = "tz1Ke2h7sDdakHJQh8WX4Z372du1KChsksyU"

let addr_a = "tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb"

let import input =
  match Config_import.import_string ~baker_pkh input with
  | Ok r -> r
  | Error msg -> Alcotest.fail msg

(* Bare numerals such as [fee: 0] are parsed as integers. *)
let test_integer_payouts () =
  let r = import "{ payouts: { fee: 0, minimum_payout_amount: 1 } }" in
  Alcotest.(check (float 0.0)) "integer fee" 0.0 r.config.baker_fee ;
  Alcotest.(check int64) "integer min payout" 1_000_000L r.config.min_payout ;
  Alcotest.(check int) "both fields counted" 2 r.imported_fields

let test_float_payouts () =
  let r = import "{ payouts: { fee: 0.0, minimum_payout_amount: 1.5 } }" in
  Alcotest.(check (float 0.0)) "float fee" 0.0 r.config.baker_fee ;
  Alcotest.(check int64) "float min payout" 1_500_000L r.config.min_payout

let test_integer_requirements () =
  let r = import "{ delegators: { requirements: { minimum_balance: 10 } } }" in
  Alcotest.(check int64) "integer min balance" 10_000_000L r.config.min_balance

let test_integer_overrides () =
  let input =
    Printf.sprintf
      "{ delegators: { overrides: { %s: { fee: 0, minimum_balance: 2, \
       maximum_balance: 100 } }, fee_overrides: { %s: 1 } } }"
      addr_a
      addr_a
  in
  let r = import input in
  match r.config.delegator_overrides with
  | [(_, ovr); (_, fee_ovr)] ->
      Alcotest.(check (option (float 0.0)))
        "override fee"
        (Some 0.0)
        ovr.custom_fee ;
      Alcotest.(check (option int64))
        "override min balance"
        (Some 2_000_000L)
        ovr.custom_min_balance ;
      Alcotest.(check (option int64))
        "override max balance"
        (Some 100_000_000L)
        ovr.max_balance_cap ;
      Alcotest.(check (option (float 0.0)))
        "fee_overrides integer"
        (Some 1.0)
        fee_ovr.custom_fee
  | l -> Alcotest.failf "expected 2 overrides, got %d" (List.length l)

let test_integer_income_recipients () =
  let r =
    import (Printf.sprintf "{ income_recipients: { bonds: { %s: 1 } } }" addr_a)
  in
  Alcotest.(check (list (pair string (float 0.0))))
    "integer share"
    [(addr_a, 1.0)]
    r.config.bond_recipients

let () =
  Alcotest.run
    "config_import"
    [
      ( "numeric_spellings",
        [
          Alcotest.test_case "integer payouts" `Quick test_integer_payouts;
          Alcotest.test_case "float payouts" `Quick test_float_payouts;
          Alcotest.test_case
            "integer requirements"
            `Quick
            test_integer_requirements;
          Alcotest.test_case "integer overrides" `Quick test_integer_overrides;
          Alcotest.test_case
            "integer income recipients"
            `Quick
            test_integer_income_recipients;
        ] );
    ]
