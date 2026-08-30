/* test_glyph_item_alias_stubs.c — build a real PangoGlyphItem from OCaml.
 *
 * Nothing in the generated bindings produces a PangoGlyphItem: pango_itemize
 * and pango_shape are namespace-level functions, which the generator emits
 * none of, and PangoLayoutLine's runs are not bound either. So the only way
 * to exercise Glyph_item.apply_attrs from the test suite is to hand OCaml a
 * glyph item built here.
 *
 * ml_test_make_glyph_item shapes a short string through a GtkWidget's
 * PangoContext, copies the first run, and wraps the copy in the same
 * gir_record custom block the generated stubs use — so its finalizer is
 * g_boxed_free(pango_glyph_item_get_type(), ...), exactly like a glyph item
 * that came out of a binding. That is the wrapper whose pointer
 * pango_glyph_item_apply_attrs takes ownership of.
 */

#include <gtk/gtk.h>
#include <pango/pango.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include "wrappers.h"

CAMLprim value ml_test_make_glyph_item(value widget_val, value text_val)
{
  CAMLparam2(widget_val, text_val);
  GtkWidget *widget = GTK_WIDGET((gpointer)ml_gobject_ext_of_val(widget_val));
  PangoContext *context = gtk_widget_get_pango_context(widget);
  PangoLayout *layout = pango_layout_new(context);
  PangoLayoutLine *line;
  PangoGlyphItem *run;
  PangoGlyphItem *copy;

  pango_layout_set_text(layout, String_val(text_val), -1);
  line = pango_layout_get_line_readonly(layout, 0);
  if (line == NULL || line->runs == NULL) {
    g_object_unref(layout);
    caml_failwith("ml_test_make_glyph_item: no shaped runs");
  }
  run = (PangoGlyphItem *)line->runs->data;
  copy = pango_glyph_item_copy(run);
  g_object_unref(layout);
  if (copy == NULL) caml_failwith("ml_test_make_glyph_item: copy failed");

  CAMLreturn(ml_gir_record_val_ptr_with_type(pango_glyph_item_get_type(),
                                             copy));
}

/* Read a field of the glyph item's PangoItem. Reading through the wrapper
 * proves the pointer is still live: with the free loop in place this is a
 * use-after-free the moment apply_attrs has returned. */
CAMLprim value ml_test_glyph_item_num_chars(value gi_val)
{
  CAMLparam1(gi_val);
  PangoGlyphItem *gi =
    (PangoGlyphItem *)(gpointer)ml_gir_record_ptr_val(gi_val,
                                                      "PangoGlyphItem");
  if (gi == NULL || gi->item == NULL)
    caml_failwith("ml_test_glyph_item_num_chars: NULL");
  CAMLreturn(Val_int(gi->item->num_chars));
}
