/**************************************************************************/
/*                ocgtk - OCaml bindings for GTK4                         */
/*                                                                        */
/*    This program is free software; you can redistribute it              */
/*    and/or modify it under the terms of the GNU Library General         */
/*    Public License version 2, as published by the           */
/*    Free Software Foundation with the exception described in file       */
/*    COPYING which comes with the library.                               */
/*                                                                        */
/*    Based on lablgtk3 /https://github.com/garrigue/lablgtk/             */
/*                                                                        */
/**************************************************************************/

#include <string.h>
#include <stdio.h>
#include <stdint.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <glib.h>

#include "wrappers.h"
#include "value_kinds.h"

/* See wrappers.h. Non-zero while any of this file's (and ml_gobject.c's)
   custom-block finalizers is releasing a C resource that can drop the last
   reference to a GObject. */
OCGTK_THREAD_LOCAL int ocgtk_gobject_finalizer_depth = 0;

/* ==================================================================== */
/* GIR record helpers                                                   */
/* ==================================================================== */

/* Custom-block payload: GType captured at allocation time + boxed pointer.
 * type == 0 means "no registered GType" — the finalizer falls back to
 * g_free, preserving the historical behaviour for plain (non-boxed)
 * records. When type is set and registered as a boxed type, the
 * finalizer dispatches to g_boxed_free so per-type destructors run
 * (e.g. gtk_tree_path_free, not g_free). */
typedef struct {
    GType type;
    void *ptr;
} gir_record_box;

static void finalize_gir_record(value v) {
    gir_record_box *box = (gir_record_box*)Data_custom_val(v);
    if (box->ptr == NULL) return;
    if (box->type != 0 && G_TYPE_IS_BOXED(box->type)) {
        /* A boxed type's free function is arbitrary C, and some of them
         * release GObject references: PangoItem's drops its PangoFont,
         * GtkTreeRowReference detaches from a model. Any of those can be the
         * last reference and provoke exactly the dispose-emits-a-signal crash
         * finalize_gobject below guards against, so it takes the same
         * counter. (g_free cannot run user code and does not need it.) */
        ocgtk_gobject_finalizer_depth++;
        g_boxed_free(box->type, box->ptr);
        ocgtk_gobject_finalizer_depth--;
    } else {
        g_free(box->ptr);
    }
}

struct custom_operations ocgtk_gir_record_ops = {
    "ocgtk.gir_record",
    finalize_gir_record,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default
};

CAMLexport value ml_gir_record_val_ptr_with_type(GType type, const void *src) {
    CAMLparam0();
    CAMLlocal1(v);

    if (src == NULL) caml_failwith("ml_gir_record_val_ptr_with_type: NULL source");

    v = caml_alloc_custom(&ocgtk_gir_record_ops, sizeof(gir_record_box), 0, 1);
    gir_record_box *box = (gir_record_box*)Data_custom_val(v);
    box->type = type;
    box->ptr = (void*)src;

    CAMLreturn(v);
}

CAMLexport value ml_gir_record_val_ptr(const void *src) {
    return ml_gir_record_val_ptr_with_type(0, src);
}

CAMLexport const void *ml_gir_record_ptr_val(value v, const char *type_name) {
    CAMLparam1(v);

    if (Tag_val(v) != Custom_tag ||
        Custom_ops_val(v) != &ocgtk_gir_record_ops) {
        char msg[256];
        const char *actual =
            (Tag_val(v) == Custom_tag)
            ? Custom_ops_val(v)->identifier
            : "non-custom block";
        snprintf(msg, sizeof(msg),
            "ml_gir_record_ptr_val: expected gir_record custom block for %s, got %s",
            type_name, actual);
        caml_failwith(msg);
    }

    const gir_record_box *box = (const gir_record_box*)Data_custom_val(v);
    if (box->ptr == NULL)
        caml_failwith("ml_gir_record_ptr_val: NULL record pointer");

    CAMLreturnT(const void*, box->ptr);
}

/* ==================================================================== */
/* GObject helpers with automatic reference counting                    */
/* ==================================================================== */


static void finalize_gobject(value v) {
    void *ptr = *((void**)Data_custom_val(v));
    if (ptr != NULL) {
        /* This unref can be the last one, in which case GTK runs dispose and
         * dispose emits signals -- while we are inside a custom-block
         * finalizer, i.e. inside the OCaml collector. ml_closure_marshal
         * checks this counter and refuses to call back into OCaml (which
         * would allocate, re-entering the collector) for the duration.
         *
         * The unref itself is not deferred to a g_idle_add: that would make
         * every wrapper's disposal wait on a main loop actually iterating, so
         * a program (or a test) that has none would never free anything, and
         * it would move destruction to an arbitrary later point that callers
         * observing ref counts cannot predict. Refusing the callback keeps
         * the lifetime exactly where it was and costs only the handler, which
         * could not have run safely in any case. */
        ocgtk_gobject_finalizer_depth++;
        g_object_unref(G_OBJECT(ptr));
        ocgtk_gobject_finalizer_depth--;
    }
}

/* Pointer-identity compare for Gobject custom blocks. Two values compare
 * equal iff they wrap the same underlying GObject pointer. Returning the
 * sign of an unsigned uintptr_t subtraction would be UB; instead compare
 * directly and yield -1 / 0 / 1. */
static int compare_gobject(value a, value b) {
    uintptr_t pa = (uintptr_t)*((void**)Data_custom_val(a));
    uintptr_t pb = (uintptr_t)*((void**)Data_custom_val(b));
    if (pa == pb) return 0;
    return (pa < pb) ? -1 : 1;
}

/* Hash function: derive a stable hash from the pointer value. Wide
 * pointers are folded into intnat by XOR of high/low halves on 64-bit
 * platforms; on 32-bit the cast is lossless. */
static intnat hash_gobject(value v) {
    uintptr_t p = (uintptr_t)*((void**)Data_custom_val(v));
#if UINTPTR_MAX > 0xFFFFFFFFu
    return (intnat)((p ^ (p >> 32)) & 0x7FFFFFFFu);
#else
    return (intnat)(p & 0x7FFFFFFFu);
#endif
}

struct custom_operations ocgtk_gobject_ops = {
    "ocgtk.gobject",
    finalize_gobject,
    compare_gobject,
    hash_gobject,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

/* Pointer-identity equality between two Gobject.obj custom blocks.
 * Distinct from [Stdlib.(=)] only in being explicit about identity
 * semantics — both now agree because compare_gobject is installed,
 * but [same] documents the intent at the call site. */
CAMLprim value ml_gobject_same(value a, value b) {
    CAMLparam2(a, b);
    if (Tag_val(a) != Custom_tag || Custom_ops_val(a) != &ocgtk_gobject_ops)
        caml_invalid_argument("ml_gobject_same: not a GObject custom block");
    if (Tag_val(b) != Custom_tag || Custom_ops_val(b) != &ocgtk_gobject_ops)
        caml_invalid_argument("ml_gobject_same: not a GObject custom block");
    void *pa = *((void**)Data_custom_val(a));
    void *pb = *((void**)Data_custom_val(b));
    CAMLreturn(Val_bool(pa == pb));
}

CAMLexport value ml_gobject_val_of_ext(const void *gobject) {
    CAMLparam0();
    CAMLlocal1(v);

    if (gobject == NULL) {
        caml_failwith("ml_gobject_val_of_ext: NULL GObject");
    }

    /* Just wrap the pointer in a custom block with finalizer.
       Caller is responsible for managing refcount based on transfer-ownership. */
    v = caml_alloc_custom(&ocgtk_gobject_ops, sizeof(void*), 0, 1);
    *((void**)Data_custom_val(v)) = (void*)gobject;

    CAMLreturn(v);
}

CAMLexport const void* ml_gobject_ext_of_val(value val) {
    CAMLparam1(val);
    CAMLreturnT(const void*, *((const void**)Data_custom_val(val)));
}

CAMLexport value ml_gobject_val_of_ext_option(const void *gobject) {
    CAMLparam0();
    CAMLlocal1(some);

    if (gobject == NULL) {
        CAMLreturn(Val_none);
    }

    some = caml_alloc(1, 0);
    Store_field(some, 0, ml_gobject_val_of_ext(gobject));
    CAMLreturn(some);
}

/* ==================================================================== */
/* Ref-counted non-GObject fundamentals                                 */
/* ==================================================================== */

/* GtkExpression, GskRenderNode, GdkEvent and GParamSpec-rooted types are
 * ref-counted GTypeInstance hierarchies that are NOT GObjects: every
 * g_object_unref(G_OBJECT(ptr)) on one is an invalid cast. The custom
 * block captures the type's own unref alongside the pointer, so the
 * finalizer releases the reference the wrapper owns with the right
 * function. The pointer is the FIRST payload word, matching the gobject
 * block's layout. */
typedef struct {
    void *ptr;
    GDestroyNotify unref;
} refcounted_box;

static void finalize_refcounted(value v) {
    refcounted_box *box = (refcounted_box*)Data_custom_val(v);
    if (box->ptr == NULL || box->unref == NULL) return;
    /* An unref can be the last one and run arbitrary teardown — e.g. a
     * GtkObjectExpression drops its watched GObject. Same re-entry hazard
     * as finalize_gobject, same guard. */
    ocgtk_gobject_finalizer_depth++;
    box->unref(box->ptr);
    ocgtk_gobject_finalizer_depth--;
}

/* Pointer-identity compare/hash, mirroring the gobject block. */
static int compare_refcounted(value a, value b) {
    uintptr_t pa = (uintptr_t)((refcounted_box*)Data_custom_val(a))->ptr;
    uintptr_t pb = (uintptr_t)((refcounted_box*)Data_custom_val(b))->ptr;
    if (pa == pb) return 0;
    return (pa < pb) ? -1 : 1;
}

static intnat hash_refcounted(value v) {
    uintptr_t p = (uintptr_t)((refcounted_box*)Data_custom_val(v))->ptr;
#if UINTPTR_MAX > 0xFFFFFFFFu
    return (intnat)((p ^ (p >> 32)) & 0x7FFFFFFFu);
#else
    return (intnat)(p & 0x7FFFFFFFu);
#endif
}

struct custom_operations ocgtk_refcounted_ops = {
    "ocgtk.refcounted",
    finalize_refcounted,
    compare_refcounted,
    hash_refcounted,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

CAMLexport value ml_refcounted_val_of_ext(const void *ptr, GDestroyNotify unref) {
    CAMLparam0();
    CAMLlocal1(v);

    if (ptr == NULL)
        caml_failwith("ml_refcounted_val_of_ext: NULL pointer");

    /* Like ml_gobject_val_of_ext, the block does not take a reference —
     * the caller hands over one it owns (transfer-full), or takes one
     * first with the type's own ref function. */
    v = caml_alloc_custom(&ocgtk_refcounted_ops, sizeof(refcounted_box), 0, 1);
    refcounted_box *box = (refcounted_box*)Data_custom_val(v);
    box->ptr = (void*)ptr;
    box->unref = unref;

    CAMLreturn(v);
}

CAMLexport value ml_refcounted_val_of_ext_option(const void *ptr,
                                                 GDestroyNotify unref) {
    CAMLparam0();
    CAMLlocal1(some);

    if (ptr == NULL)
        CAMLreturn(Val_none);

    some = caml_alloc(1, 0);
    Store_field(some, 0, ml_refcounted_val_of_ext(ptr, unref));
    CAMLreturn(some);
}

CAMLexport const void *ml_refcounted_ext_of_val(value v) {
    CAMLparam1(v);

    if (Tag_val(v) != Custom_tag ||
        Custom_ops_val(v) != &ocgtk_refcounted_ops) {
        const char *actual =
            (Tag_val(v) == Custom_tag)
            ? Custom_ops_val(v)->identifier
            : "non-custom block";
        char msg[192];
        snprintf(msg, sizeof(msg),
            "ml_refcounted_ext_of_val: expected refcounted custom block, got %s",
            actual);
        caml_failwith(msg);
    }

    const refcounted_box *box = (const refcounted_box*)Data_custom_val(v);
    if (box->ptr == NULL)
        caml_failwith("ml_refcounted_ext_of_val: NULL pointer");

    CAMLreturnT(const void*, box->ptr);
}

/* ========================================================================= */
/* Error Handling - Result type support for GError                          */
/* ========================================================================= */

/* Construct an Ok result value */
value Res_Ok(value v) {
    CAMLparam1(v);
    CAMLlocal1(result);
    result = caml_alloc(1, 0);  /* Ok is tag 0 */
    Store_field(result, 0, v);
    CAMLreturn(result);
}

/* Construct an Error result value */
value Res_Error(value v) {
    CAMLparam1(v);
    CAMLlocal1(result);
    result = caml_alloc(1, 1);  /* Error is tag 1 */
    Store_field(result, 0, v);
    CAMLreturn(result);
}

/* ==================================================================== */
/* Value-kinds registry classifier                                      */
/* ==================================================================== */

/* Returns the kind of an arbitrary OCaml value.
 * Fast path: Is_long for immediates. Custom blocks dispatch by ops-pointer
 * identity against the eight registered structs. Any other heap block
 * returns OCGTK_KIND_OPAQUE_BLOCK. Safe to call on any value. */
CAMLprim value caml_ocgtk_classify(value v)
{
    CAMLparam1(v);
    CAMLreturn(Val_int((int)ocgtk_classify(v)));
}

ocgtk_kind ocgtk_classify(value v)
{
    if (Is_long(v))
        return OCGTK_KIND_INT;

    if (Is_block(v) && Tag_val(v) == Custom_tag) {
        const struct custom_operations *ops = Custom_ops_val(v);
        if (ops == &ocgtk_gobject_ops)       return OCGTK_KIND_GOBJECT;
        if (ops == &ocgtk_gir_record_ops)    return OCGTK_KIND_GIR_RECORD;
        if (ops == &ocgtk_gvariant_ops)      return OCGTK_KIND_GVARIANT;
        if (ops == &ocgtk_gvariant_type_ops) return OCGTK_KIND_GVARIANT_TYPE;
        if (ops == &ocgtk_gbytes_ops)        return OCGTK_KIND_GBYTES;
        if (ops == &ocgtk_gvalue_ops)        return OCGTK_KIND_GVALUE;
        if (ops == &ocgtk_gclosure_ops)      return OCGTK_KIND_GCLOSURE;
        if (ops == &ocgtk_refcounted_ops)    return OCGTK_KIND_REFCOUNTED;
    }

    return OCGTK_KIND_OPAQUE_BLOCK;
}

/* ==================================================================== */
/* GError custom block                                                  */
/* ==================================================================== */

static void finalize_gerror(value v) {
    GError *err = GError_val(v);
    if (err != NULL) g_error_free(err);
}

struct custom_operations ocgtk_gerror_ops = {
    "ocgtk.gerror",
    finalize_gerror,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

/* Val_GError: copy a GError into a custom block that owns the copy. */
value Val_GError(const GError *error) {
    CAMLparam0();
    CAMLlocal1(v);

    if (error == NULL)
        caml_failwith("Val_GError: NULL error");

    v = caml_alloc_custom(&ocgtk_gerror_ops, sizeof(GError*), 0, 1);
    *((GError**)Data_custom_val(v)) = g_error_copy(error);

    CAMLreturn(v);
}

CAMLprim value ml_gerror_message(value v) {
    CAMLparam1(v);
    GError *err = GError_val(v);
    CAMLreturn(caml_copy_string(err->message ? err->message : ""));
}

CAMLprim value ml_gerror_code(value v) {
    return Val_int(GError_val(v)->code);
}

CAMLprim value ml_gerror_domain(value v) {
    return Val_int(GError_val(v)->domain);
}
