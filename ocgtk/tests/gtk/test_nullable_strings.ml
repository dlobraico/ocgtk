(** Round-trip tests for three string bindings whose GIR is missing its
    [nullable="1"], corrected through the [(nullable ...)] override.

    Each of these C entry points documents NULL as meaningful and the GIR
    simply does not say so, so the generator -- which honours the annotation
    faithfully wherever it is present -- emitted [string] where the API is
    [string option]:

    - [gtk_widget_set_name(w, NULL)] resets the widget to having no name of its
      own, after which [gtk_widget_get_name] answers the class name rather than
      the empty string. The CSS matcher tells the two apart, so a caller that
      set a name and wanted to take it away again could not.

    - [gtk_stack_page_set_title(page, NULL)] leaves a page untitled, which a
      [GtkStackSwitcher] draws as no button; [""] gives it a blank button that
      is still clickable. The getter was already annotated, so the pair was
      asymmetric -- a title read back as [None] could not be written back.

    - [GtkPasswordEntry:placeholder-text] defaults to NULL, and the generated
      getter handed that straight to [caml_copy_string]. That one is a *crash*
      rather than a wrong answer, and reading the placeholder of a fresh
      password entry (the case below) is what runs into it. GtkEntry and
      GtkSearchEntry carry the same property correctly annotated, which is why
      the three entry kinds could not share a rule. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module Overlay = Wrappers.Overlay
module Label = Wrappers.Label
module Stack = Wrappers.Stack
module Stack_page = Wrappers.Stack_page
module Password_entry = Wrappers.Password_entry

let require_gtk = Gtk_test_helpers.require_gtk
let string_opt = Alcotest.(option string)

(* gtk_widget_get_name never answers NULL -- it falls back to the class name --
   so the observable difference between "unset" and "" is which of those two
   comes back. *)
let test_widget_name_round_trip () =
  let w = (Overlay.new_ () :> Widget.t) in
  let class_default = Widget.get_name w in
  check bool "a fresh widget reports its class name" true
    (String.length class_default > 0);
  Widget.set_name w (Some "chosen");
  check string "the name that was set" "chosen" (Widget.get_name w);
  Widget.set_name w (Some "");
  check string "the empty string is a name, and is kept" ""
    (Widget.get_name w);
  Widget.set_name w None;
  check string "None restores the class default" class_default
    (Widget.get_name w)

let test_stack_page_title_round_trip () =
  let stack = Stack.new_ () in
  let child = (Label.new_ (Some "body") :> Widget.t) in
  let page = Stack.add_named stack child (Some "one") in
  check string_opt "a page added without a title has none" None
    (Stack_page.get_title page);
  Stack_page.set_title page (Some "Titled");
  check string_opt "the title that was set" (Some "Titled")
    (Stack_page.get_title page);
  Stack_page.set_title page (Some "");
  check string_opt "the empty string is a title, and is kept" (Some "")
    (Stack_page.get_title page);
  Stack_page.set_title page None;
  check string_opt "None takes the title away again" None
    (Stack_page.get_title page)

(* The first read is the one that used to crash: the property's default is
   NULL and the stub handed that to caml_copy_string.

   The write of [None] is a second, separate thing the old binding could not
   express at all, and what GTK does with it is worth writing down rather than
   assuming: measured on GTK 4.22, [gtk_password_entry_set_placeholder_text
   (e, NULL)] does not restore the unset state -- the property reads back as
   [Some ""] afterwards, because the placeholder lives on an internal GtkText
   whose own setter normalises NULL to the empty string once it exists. So
   [None] here means "no placeholder", not "back to how it was", and the
   binding's job is only to let the call be made and to report the answer
   truthfully. Widget.name and StackPage.title, above, do restore their unset
   state. *)
let test_password_entry_placeholder_round_trip () =
  let e = Password_entry.new_ () in
  check string_opt "a fresh password entry has no placeholder" None
    (Password_entry.get_placeholder_text e);
  Password_entry.set_placeholder_text e (Some "Password");
  check string_opt "the placeholder that was set" (Some "Password")
    (Password_entry.get_placeholder_text e);
  Password_entry.set_placeholder_text e None;
  check string_opt "writing None leaves GTK's own empty placeholder" (Some "")
    (Password_entry.get_placeholder_text e)

(* And the getter is genuinely a three-state one: unset before anything is
   written, and [Some ""] after an empty write -- so [None] is not a stand-in
   for "empty" that the caller could have got from a plain [string] binding. *)
let test_password_entry_empty_is_not_none () =
  let e = Password_entry.new_ () in
  check string_opt "unset before any write" None
    (Password_entry.get_placeholder_text e);
  Password_entry.set_placeholder_text e (Some "");
  check string_opt "an empty placeholder is Some \"\", not None" (Some "")
    (Password_entry.get_placeholder_text e)

let () =
  run "Nullable string bindings"
    [
      ( "round trips",
        [
          test_case "Widget.set_name None" `Quick
            (require_gtk test_widget_name_round_trip);
          test_case "Stack_page.set_title None" `Quick
            (require_gtk test_stack_page_title_round_trip);
          test_case "Password_entry placeholder" `Quick
            (require_gtk test_password_entry_placeholder_round_trip);
          test_case "Password_entry empty vs unset" `Quick
            (require_gtk test_password_entry_empty_is_not_none);
        ] );
    ]
