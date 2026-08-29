/* GENERATED CODE - DO NOT EDIT */
/* C bindings for GestureClick */

#include <gtk/gtk.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/hash.h>
#include <caml/custom.h>
#include "wrappers.h"
#include "converters.h"

#include <gtk/gtk.h>
/* Include library-specific type conversions and forward declarations */
#include "gtk_decls.h"


CAMLexport CAMLprim value ml_gtk_gesture_click_new(value unit)
{
CAMLparam1(unit);

GtkGestureClick *obj = gtk_gesture_click_new();
/* score-library-eqr: gtk_gesture_click_new is transfer-full and GtkGestureClick is NOT
 * GInitiallyUnowned -- the return is already a single owned, non-floating
 * reference, so the generator boilerplate g_object_ref_sink here added a
 * second reference nothing ever dropped (bounded leak per attach). Same
 * class as ml_memory_texture_gen.c's T5 fix; gir_gen now gates ref_sink
 * on the ctor return transfer, so regeneration converges -- until then,
 * re-apply this removal on any vendor re-sync (docs/dev-notes.md). */

CAMLreturn(Val_GtkGestureClick(obj));
}