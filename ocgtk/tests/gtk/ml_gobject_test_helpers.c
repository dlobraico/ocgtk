/**************************************************************************/
/*                ocgtk - OCaml bindings for GTK4                         */
/**************************************************************************/

#include <string.h>
#include <glib.h>
#include <glib-object.h>

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/custom.h>

extern int ml_closure_exception_flag;
extern gpointer ml_gobject_ext_of_val(value v);

#define GClosure_val(val) (*((GClosure**)Data_custom_val(val)))

static GType test_flags_type_id = G_TYPE_INVALID;

static void ensure_test_types(void)
{
    if (test_flags_type_id != G_TYPE_INVALID)
        return;

    static GFlagsValue test_flags_values[] = {
        { 1, (gchar *)"A", (gchar *)"A" },
        { 2, (gchar *)"B", (gchar *)"B" },
        { 3, (gchar *)"AB", (gchar *)"AB" },
        { 0, NULL, NULL }
    };

    test_flags_type_id = g_flags_register_static("TestFlags", test_flags_values);
}

CAMLprim value ml_test_invoke_closure_void(value closure_val)
{
    CAMLparam1(closure_val);
    GClosure *closure = GClosure_val(closure_val);

    g_closure_invoke(closure, NULL, 0, NULL, NULL);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_invoke_closure_int(value closure_val, value arg_val)
{
    CAMLparam2(closure_val, arg_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue param = G_VALUE_INIT;

    g_value_init(&param, G_TYPE_INT);
    g_value_set_int(&param, Int_val(arg_val));

    g_closure_invoke(closure, NULL, 1, &param, NULL);

    g_value_unset(&param);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_invoke_closure_string(value closure_val, value arg_val)
{
    CAMLparam2(closure_val, arg_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue param = G_VALUE_INIT;

    g_value_init(&param, G_TYPE_STRING);
    g_value_set_string(&param, String_val(arg_val));

    g_closure_invoke(closure, NULL, 1, &param, NULL);

    g_value_unset(&param);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_invoke_closure_two_ints(value closure_val, value arg1_val, value arg2_val)
{
    CAMLparam3(closure_val, arg1_val, arg2_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue params[2] = {G_VALUE_INIT, G_VALUE_INIT};

    g_value_init(&params[0], G_TYPE_INT);
    g_value_set_int(&params[0], Int_val(arg1_val));

    g_value_init(&params[1], G_TYPE_INT);
    g_value_set_int(&params[1], Int_val(arg2_val));

    g_closure_invoke(closure, NULL, 2, params, NULL);

    g_value_unset(&params[0]);
    g_value_unset(&params[1]);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_invoke_closure_boolean(value closure_val, value arg_val)
{
    CAMLparam2(closure_val, arg_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue param = G_VALUE_INIT;

    g_value_init(&param, G_TYPE_BOOLEAN);
    g_value_set_boolean(&param, Bool_val(arg_val));

    g_closure_invoke(closure, NULL, 1, &param, NULL);

    g_value_unset(&param);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_invoke_closure_double(value closure_val, value arg_val)
{
    CAMLparam2(closure_val, arg_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue param = G_VALUE_INIT;

    g_value_init(&param, G_TYPE_DOUBLE);
    g_value_set_double(&param, Double_val(arg_val));

    g_closure_invoke(closure, NULL, 1, &param, NULL);

    g_value_unset(&param);

    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_reset_closure_exception_flag(value unit)
{
    CAMLparam1(unit);
    ml_closure_exception_flag = 0;
    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_check_closure_exception_flag(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_bool(ml_closure_exception_flag));
}

CAMLprim value ml_test_invoke_closure_flags_return_bool(value closure_val, value flags_val)
{
    CAMLparam2(closure_val, flags_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue param = G_VALUE_INIT;
    GValue return_value = G_VALUE_INIT;

    ensure_test_types();

    g_value_init(&param, test_flags_type_id);
    g_value_set_flags(&param, Int_val(flags_val));

    g_value_init(&return_value, G_TYPE_BOOLEAN);

    g_closure_invoke(closure, &return_value, 1, &param, NULL);

    gboolean result = g_value_get_boolean(&return_value);

    g_value_unset(&param);
    g_value_unset(&return_value);

    CAMLreturn(Val_bool(result));
}

CAMLprim value ml_test_invoke_closure_mixed_return_bool(value closure_val,
                                                         value int_arg,
                                                         value string_arg,
                                                         value obj_arg)
{
    CAMLparam4(closure_val, int_arg, string_arg, obj_arg);
    GClosure *closure = GClosure_val(closure_val);
    GValue params[3] = {G_VALUE_INIT, G_VALUE_INIT, G_VALUE_INIT};
    GValue return_value = G_VALUE_INIT;

    g_value_init(&params[0], G_TYPE_INT);
    g_value_set_int(&params[0], Int_val(int_arg));

    g_value_init(&params[1], G_TYPE_STRING);
    g_value_set_string(&params[1], String_val(string_arg));

    g_value_init(&params[2], G_TYPE_OBJECT);
    if (Is_block(obj_arg)) {
        g_value_set_object(&params[2], G_OBJECT(ml_gobject_ext_of_val(Some_val(obj_arg))));
    }

    g_value_init(&return_value, G_TYPE_BOOLEAN);

    g_closure_invoke(closure, &return_value, 3, params, NULL);

    gboolean result = g_value_get_boolean(&return_value);

    g_value_unset(&params[0]);
    g_value_unset(&params[1]);
    g_value_unset(&params[2]);
    g_value_unset(&return_value);

    CAMLreturn(Val_bool(result));
}

CAMLprim value ml_test_invoke_closure_return_int(value closure_val)
{
    CAMLparam1(closure_val);
    GClosure *closure = GClosure_val(closure_val);
    GValue return_value = G_VALUE_INIT;

    g_value_init(&return_value, G_TYPE_INT);

    g_closure_invoke(closure, &return_value, 0, NULL, NULL);

    gint result = g_value_get_int(&return_value);

    g_value_unset(&return_value);

    CAMLreturn(Val_int(result));
}

/* ==================================================================== */
/* Capturing ocgtk's own dropped-emission report                        */
/*                                                                      */
/* The property under test is that the report ml_closure_marshal emits  */
/* when it refuses an emission is at a level G_DEBUG=fatal-warnings     */
/* does NOT make fatal -- because before it was rate-limited, every     */
/* dropped emission was a g_warning, and under that (very common) env   */
/* var a program that had merely lost a handler started aborting.       */
/*                                                                      */
/* This is asserted in-process rather than by running the suite under   */
/* G_DEBUG=fatal-warnings, which was the first attempt and was wrong:   */
/* that env var is process-wide and makes EVERY warning fatal, so any   */
/* environmental GTK warning kills the run. It does, reliably, in a nix */
/* build sandbox --                                                     */
/*   Gtk-WARNING **: Unable to acquire session bus: Could not connect   */
/* -- which has nothing to do with this binding. Asserting the level    */
/* directly is both narrower and stronger: it pins WHICH level we emit, */
/* not merely that one particular environment did not happen to abort.  */
/* ==================================================================== */

static GLogLevelFlags ocgtk_report_levels[64];
static guint ocgtk_report_count = 0;
static guint ocgtk_report_message_count = 0;
static guint ocgtk_report_handler_id = 0;

static void ocgtk_capture_handler(const gchar *domain, GLogLevelFlags level,
                                  const gchar *message, gpointer user_data)
{
    if (message != NULL && strstr(message, "ocgtk: dropping") != NULL) {
        if (ocgtk_report_count < G_N_ELEMENTS(ocgtk_report_levels))
            ocgtk_report_levels[ocgtk_report_count] = level;
        ocgtk_report_count++;
        if ((level & G_LOG_LEVEL_MASK) == G_LOG_LEVEL_MESSAGE)
            ocgtk_report_message_count++;
        /* Swallowed: the point is the level, and the suite's own logs stay
         * readable. Fatality is applied by g_logv AFTER the handler returns,
         * so swallowing here does not hide an abort. */
        return;
    }
    g_log_default_handler(domain, level, message, user_data);
}

/* Start recording. Installs a handler for the default (NULL) domain, which
 * is the domain ml_gobject.c logs under. */
CAMLprim value ml_test_capture_reports_start(value unit)
{
    CAMLparam1(unit);
    ocgtk_report_count = 0;
    ocgtk_report_message_count = 0;
    if (ocgtk_report_handler_id == 0)
        ocgtk_report_handler_id = g_log_set_handler(
            NULL,
            (GLogLevelFlags)(G_LOG_LEVEL_MASK | G_LOG_FLAG_FATAL
                             | G_LOG_FLAG_RECURSION),
            ocgtk_capture_handler, NULL);
    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_capture_reports_stop(value unit)
{
    CAMLparam1(unit);
    if (ocgtk_report_handler_id != 0) {
        g_log_remove_handler(NULL, ocgtk_report_handler_id);
        ocgtk_report_handler_id = 0;
    }
    CAMLreturn(Val_unit);
}

CAMLprim value ml_test_captured_report_count(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_int((int)ocgtk_report_count));
}

/* Level of the nth captured report, or 0 if there was no such report. */
CAMLprim value ml_test_captured_report_level(value n_val)
{
    CAMLparam1(n_val);
    int n = Int_val(n_val);
    if (n < 0 || (guint)n >= ocgtk_report_count
        || (guint)n >= G_N_ELEMENTS(ocgtk_report_levels))
        CAMLreturn(Val_int(0));
    CAMLreturn(Val_int((int)ocgtk_report_levels[n]));
}

/* How many of the captured reports went out at MESSAGE level. This is the
   rate limit itself: the marshaller calls the reporter on every dropped
   emission, and only the first of them is a MESSAGE -- the rest are DEBUG,
   which the default handler discards unless G_MESSAGES_DEBUG asks for it. */
CAMLprim value ml_test_captured_message_count(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_int((int)ocgtk_report_message_count));
}

CAMLprim value ml_test_log_level_message(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_int((int)G_LOG_LEVEL_MESSAGE));
}

CAMLprim value ml_test_log_level_debug(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_int((int)G_LOG_LEVEL_DEBUG));
}

/* Exactly the mask GLib arms for G_DEBUG=fatal-warnings (glib-init.c:
   g_log_set_always_fatal (fatal_mask | G_LOG_LEVEL_WARNING |
   G_LOG_LEVEL_CRITICAL)). Taken from GLib's own constants rather than
   spelled as a number so it tracks the library we compile against. */
CAMLprim value ml_test_fatal_warnings_mask(value unit)
{
    CAMLparam1(unit);
    CAMLreturn(Val_int((int)(G_LOG_LEVEL_WARNING | G_LOG_LEVEL_CRITICAL)));
}
