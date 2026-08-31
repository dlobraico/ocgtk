/* test_refcounted_fundamentals_stubs.c — count GLib warnings/criticals.
 *
 * The broken shape this suite pins is a wrapper finalizing a
 * GtkExpression (or GskRenderNode, GdkEvent) with
 * g_object_unref(G_OBJECT(ptr)) — an invalid cast that GLib reports as a
 * CRITICAL from the GLib-GObject domain ("invalid unclassed pointer" /
 * "assertion 'G_IS_OBJECT (object)' failed") at every collection. The
 * fixed wrappers finalize with the type's own unref and stay silent.
 *
 * A handler is installed for the domains those reports come from and the
 * test asserts the count stays zero across construction, collection and
 * use. Counting instead of making them fatal keeps the failure mode a
 * readable [FAIL] rather than an abort, and arms nothing process-wide.
 */

#include <gtk/gtk.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include "wrappers.h"

static gint ocgtk_test_critical_count = 0;
static guint handler_gobject = 0;
static guint handler_gtk = 0;

static void count_handler(const gchar *domain, GLogLevelFlags level,
                          const gchar *message, gpointer user_data)
{
  (void)user_data;
  if (level & (G_LOG_LEVEL_CRITICAL | G_LOG_LEVEL_WARNING))
    ocgtk_test_critical_count++;
  g_log_default_handler(domain, level, message, NULL);
}

CAMLprim value ml_test_criticals_start(value unit)
{
  CAMLparam1(unit);
  ocgtk_test_critical_count = 0;
  if (handler_gobject == 0)
    handler_gobject = g_log_set_handler(
        "GLib-GObject",
        (GLogLevelFlags)(G_LOG_LEVEL_CRITICAL | G_LOG_LEVEL_WARNING
                         | G_LOG_FLAG_FATAL | G_LOG_FLAG_RECURSION),
        count_handler, NULL);
  if (handler_gtk == 0)
    handler_gtk = g_log_set_handler(
        "Gtk",
        (GLogLevelFlags)(G_LOG_LEVEL_CRITICAL | G_LOG_LEVEL_WARNING
                         | G_LOG_FLAG_FATAL | G_LOG_FLAG_RECURSION),
        count_handler, NULL);
  CAMLreturn(Val_unit);
}

CAMLprim value ml_test_criticals_count(value unit)
{
  CAMLparam1(unit);
  CAMLreturn(Val_int(ocgtk_test_critical_count));
}
