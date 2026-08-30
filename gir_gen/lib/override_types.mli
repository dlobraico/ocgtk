(** Types for GIR generation overrides.

    Overrides are s-expression-based configuration entries that control
    generation behaviour per-entity (ignore, version override, OS guard). They
    are parsed by {!Override_parser} and applied by {!Override_apply} before the
    generation pipeline builds its type-mapping context. *)

type version_spec = { vs_version : string; vs_namespace : string option }
[@@deriving sexp, eq]
(** Version string plus an optional cross-namespace override.
    [vs_namespace = None] means use the current library's check macro;
    [vs_namespace = Some "Pango"] means use [PANGO_VERSION_CHECK]. *)

(** What to do for a specific entity or sub-component. *)
type override_action =
  | Ignore
  | Set_version of version_spec
  | Set_nullable of string list
      (** Correct a missing GIR [nullable="1"] annotation. The payload names
          what may be NULL: parameter names for a method or function, the
          literal ["return"] for its return value, and the empty list for a
          property (whose one type is both what the getter returns and what
          the setter accepts).

          This exists because the annotation is genuinely absent from the GIR
          for C functions that document NULL as meaningful --
          [gtk_widget_set_name] and [gtk_stack_page_set_title] both accept it
          (and their [glib:get-property] partners are annotated nullable),
          and [GtkPasswordEntry:placeholder-text] carries
          [default-value="NULL"] with no nullable flag. The generator honours
          [nullable] correctly everywhere it is present; nothing but the input
          data is wrong, so the correction belongs in the override table
          rather than in a hand-patched stub, and it survives regeneration. *)
  | Return_aliases_instance
      (** The elements of the returned GList/GSList ALIAS the instance
          parameter, which the callee took ownership of. Only meaningful on a
          method, and only on one whose return is a list.

          The GIR expresses "the callee takes the instance" (
          [<instance-parameter transfer-ownership="full">]) and "the caller
          owns the returned list and its elements" ([<return-value
          transfer-ownership="full">]), and both are true of
          [pango_glyph_item_apply_attrs] -- but nothing in the GIR says the
          two are the SAME pointer. Only the prose does: "This function takes
          ownership of @glyph_item; it will be reused as one of the elements
          in the list."

          It matters because the transfer-full return path frees every element
          alongside the list nodes when the element is a value-like boxed
          record (the OCaml wrapper holds an independent [g_boxed_copy]). One
          of those elements is the pointer the instance's OCaml wrapper still
          owns and will free again on collection -- a double free of the
          caller's own record. With this override the generator frees the list
          nodes only, which leaks the other elements exactly as the binding
          did before the free loop existed. Closing that leak needs the
          transfer-full INSTANCE-parameter class fixed as well (copy before
          the call), which is a separate change. *)
[@@deriving sexp, eq]

type component_override = {
  component_name : string;
  action : override_action option;
  os : Os_filter.t option;
}
[@@deriving sexp, eq]
(** Override for a sub-component of an entity (method, property, etc.).
    [action = None] with [os = Some _] means "keep the component, but guard it
    with an OS-conditional in the C stub". *)

type class_override = {
  class_name : string;
  class_action : override_action option;
  class_os : Os_filter.t option;
  constructors : component_override list;
  methods : component_override list;
  properties : component_override list;
  signals : component_override list;
}
[@@deriving sexp, eq]
(** Override for a class. *)

type interface_override = {
  interface_name : string;
  interface_action : override_action option;
  interface_os : Os_filter.t option;
  methods : component_override list;
  properties : component_override list;
  signals : component_override list;
}
[@@deriving sexp, eq]
(** Override for an interface. *)

type record_override = {
  record_name : string;
  record_action : override_action option;
  record_os : Os_filter.t option;
  fields : component_override list;
  constructors : component_override list;
  methods : component_override list;
  functions : component_override list;
      (** Record-level functions. Parsed from [(function ...)] inside a
          [(record ...)] block. Distinct from top-level
          [library_overrides.functions] (namespace-level). *)
}
[@@deriving sexp, eq]
(** Override for a record. *)

type enum_override = {
  enum_name : string;
  enum_action : override_action option;
  enum_os : Os_filter.t option;
  members : component_override list;
  functions : component_override list;
}
[@@deriving sexp, eq]
(** Override for an enumeration. *)

type bitfield_override = {
  bitfield_name : string;
  bitfield_action : override_action option;
  bitfield_os : Os_filter.t option;
  flags : component_override list;
      (** Populated from [(member ...)] in the sexp (same keyword as enum
          members). *)
}
[@@deriving sexp, eq]
(** Override for a bitfield.

    The sexp format uses [(member NAME ...)] for bitfield members, matching the
    enum keyword. The parser maps this to the [flags] field. *)

type header_override = { header_path : string; header_os : Os_filter.t option }
[@@deriving sexp, eq]
(** Override for a C [#include] header emitted in the generated [*_decls.h]
    file. [header_os = Some (Os_only ["linux"])] wraps the include in
    [#ifdef __linux__]. *)

type library_overrides = {
  library_name : string;
  classes : class_override list;
  interfaces : interface_override list;
  records : record_override list;
  enums : enum_override list;
  bitfields : bitfield_override list;
  functions : component_override list;
      (** Standalone namespace-level functions. Parsed from [(function ...)] at
          the top level of the [(overrides ...)] form, not nested inside any
          entity. *)
  headers : header_override list;
      (** C [#include] headers with optional OS guards. *)
}
[@@deriving sexp, eq]
(** Top-level overrides container. *)
