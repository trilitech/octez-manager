(******************************************************************************)
(*                                                                            *)
(* SPDX-License-Identifier: MIT                                               *)
(* Copyright (c) 2025-2026 Nomadic Labs <contact@nomadic-labs.com>            *)
(*                                                                            *)
(******************************************************************************)

(** Keys management page — split-panel wallet view.

    Left panel displays keys grouped by base directory with rich metadata
    (key kind icons, truncated PKH). Right panel shows detail for the
    selected item (base directory info or per-key metadata with balances).

    Keys are loaded from:
    - The default Octez client directory (~/.tezos-client)
    - All managed base directories registered in the directory registry *)

(** Page name for navigation *)
val name : string

(** Page implementation satisfying the Miaou TUI page signature. *)
module Page : Miaou.Core.Tui_page.PAGE_SIG

(** Register the page in the global page registry *)
val register : unit -> unit

(** Get all keys from all base directories (default + managed).
    Returns a list of (key_hash, alias, base_dir) tuples.
    Performs I/O — should not be called from render functions. *)
val get_all_keys : unit -> (string * string * string) list

(**/**)

module Internal_for_tests : sig
  (** Get the default client base directory (~/.tezos-client) *)
  val default_client_base_dir : unit -> string

  (** Get all base directories to scan for keys (default + managed, deduplicated). *)
  val get_all_base_dirs : unit -> string list

  (** Format a network-selection modal entry from a label, an optional
      spendable balance in mutez, and the syncing flag. *)
  val format_network_choice :
    label:string -> balance:string option -> syncing:bool -> string

  (** Command line used to forget a key. [--force] (which also deletes secret
      keys) is only included when the entry has a public or secret key. *)
  val forget_args :
    client:string ->
    base_dir:string ->
    Octez_manager_lib.Keys_reader.key_metadata ->
    string list

  (** Open the confirmation flow for forgetting a key. *)
  val action_forget :
    base_dir:string -> Octez_manager_lib.Keys_reader.key_metadata -> unit
end

(**/**)
