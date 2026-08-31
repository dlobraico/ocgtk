(** The transfer-full char* leak, measured.

    gtk_text_buffer_get_text hands back an owned string; the old stub
    copied it with caml_copy_string and never freed the original. The
    backlog's reproduction: 200 whole-buffer reads of a 1 MB
    GtkTextBuffer grew RSS by 201 MB and Gc.full_major reclaimed none of
    it — sustained typing in bonsai_gtk leaked ~1 MB per keystroke. The
    fixed stub routes through copy_string_g_free.

    The assertion is deliberately generous: the broken binding grows by
    the full 200 MB, the fixed one by whatever allocator noise the same
    200 reads cost through the OCaml heap (measured well under 20 MB), so
    a 100 MB threshold separates the two by half an order of magnitude on
    either side without inviting flakes. glibc serves 1 MB allocations
    with mmap, so freed buffers genuinely leave RSS. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Text_buffer = Wrappers.Text_buffer

let require_gtk = Gtk_test_helpers.require_gtk

(* VmRSS in kilobytes, from /proc/self/status. *)
let rss_kb () =
  let ic = open_in "/proc/self/status" in
  let rec find () =
    match input_line ic with
    | line when String.length line > 6 && String.sub line 0 6 = "VmRSS:" ->
        Scanf.sscanf (String.sub line 6 (String.length line - 6)) " %d" Fun.id
    | _ -> find ()
    | exception End_of_file -> 0
  in
  let v = find () in
  close_in ic;
  v

let test_whole_buffer_reads_do_not_leak () =
  let buffer = Text_buffer.new_ None in
  Text_buffer.set_text buffer (String.make 1_000_000 'x') (-1);
  (* One read up front so lazy allocations (buffer btree, first OCaml
     string) are paid before the baseline is taken. *)
  let read_all () =
    Text_buffer.get_text buffer
      (Text_buffer.get_start_iter buffer)
      (Text_buffer.get_end_iter buffer)
      false
  in
  check int "the buffer really holds a megabyte" 1_000_000
    (String.length (read_all ()));
  Gc.full_major ();
  let before_kb = rss_kb () in
  check bool "RSS is readable on this platform" true (before_kb > 0);
  for _ = 1 to 200 do
    ignore (Sys.opaque_identity (read_all ()))
  done;
  Gc.full_major ();
  let grown_kb = rss_kb () - before_kb in
  check bool
    (Printf.sprintf
       "RSS grew %d KB over 200 whole-buffer reads (leak was ~201000 KB, \
        threshold 100000 KB)"
       grown_kb)
    true
    (grown_kb < 100_000)

let () =
  run "TextBuffer string ownership"
    [
      ( "transfer-full char* returns",
        [
          test_case "200 whole-buffer reads keep RSS flat" `Quick
            (require_gtk test_whole_buffer_reads_do_not_leak);
        ] );
    ]
