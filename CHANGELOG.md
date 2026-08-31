# Changelog

All notable changes to **ocgtk** are documented here. Entries are grouped by
release; the `0.1~preview*` series is the initial preview track toward a
usable OCaml GTK 4 binding library.

## [Unreleased]

### Behaviour change — signal handlers reached from a GObject finaliser no longer run

**If you connect a handler to a signal an object's `dispose` emits — `destroy`
on a `GtkWidget`, `unrealize`, `unmap`, any `notify::` — that handler now stops
firing when the object is disposed by the OCaml collector.** It is dropped, and
the binding says so once per process at `G_LOG_LEVEL_MESSAGE`. Handlers on
objects you dispose yourself, or signals you emit yourself, are untouched.

This is not only a crash fix, and it is not a no-op for existing code. Before,
such a handler ran — measured, ten times out of ten for a handler that did not
allocate. Anything you used `destroy` or `notify::` for as cleanup (removing
yourself from a registry, decrementing a live-object count, flushing state) now
silently stops happening.

Why it cannot keep running: the collector calls a wrapper's custom-block
finaliser, the finaliser's `g_object_unref` can be the last one, GTK's dispose
emits, and the marshaller then allocates in the OCaml heap and calls back into
OCaml — from inside a collection. That is not supported: a `destroy` handler
allocating a couple of hundred words segfaults (three runs, three segfaults),
and on one run a single word was enough, so no author can reason about the
threshold. The only alternatives were to run it anyway (the segfault) or to
defer every wrapper's unref to a `g_idle_add`, which would make disposal
conditional on a main loop actually iterating and leak in any program without
one.

**What to do instead:** disconnect the handler before the object can become
collectable, or hang the cleanup off something whose lifetime you control.

Three finaliser paths hold the guard — the GObject wrapper's own
`g_object_unref`, `g_value_unset` on an object-typed `GValue`, and
`g_boxed_free` — so a GValue or a boxed record that owns the last reference is
covered too.

### Fixed

- **Bare `GObject.Object` / `GObject.InitiallyUnowned` are now treated as
  GObjects for ownership.** Both were mapped with `Ts_none`, which read as
  "ownership-agnostic value", so a *borrowed* bare GObject was wrapped without
  taking a reference while the wrapper's finaliser unrefs unconditionally — one
  unbalanced unref per call. Twelve borrowed returns (`gtk_builder_get_object`,
  `gtk_widget_get_template_child`, `gtk_drop_down_get_selected_item`,
  `g_task_get_source_object`, …) and the elements of
  `gtk_builder_get_objects` now take one. Symptom before the fix: GtkBuilder's
  own objects disposed under it, then GtkBox's dispose drain loop spinning on a
  freed child forever.
- **`Glyph_item.apply_attrs` no longer frees the record its caller owns.**
  `pango_glyph_item_apply_attrs` reuses its instance parameter as one of the
  returned elements — stated only in the GIR's prose — so the transfer-full
  cleanup path was freeing a pointer the caller's wrapper still owned. A new
  `(return-aliases-instance)` override records the fact; see
  `architecture/gir_gen/overrides.md`.
- The elements of `transfer-ownership="container"` list returns take a
  reference before they are wrapped (21 sites), and 279 constructors over a
  plain `GObject` no longer `g_object_ref_sink` a reference the constructor
  already transferred.
- **By-value record out-parameters no longer point into a destroyed stack
  frame.** 202 scalar stubs (all of graphene, `GdkRectangle`,
  `PangoRectangle`) wrapped the *address* of a C stack local through an
  adopting converter — every later read was a read-after-return, and the
  finalizer freed stack memory. They now allocate-and-copy on the way out
  (`g_boxed_copy`, or `g_memdup2` for GType-less records). The two
  `PangoRectangle` inout sites additionally wrapped a `PangoRectangle**`
  as a rectangle; also fixed.
- **By-value record ARRAY out-parameters and array returns copy their
  elements too** (14 sites): stack arrays (`graphene_rect_get_vertices`,
  `box_get_vertices`, `frustum_get_planes`) wrapped `&out1[i]` of a
  fixed-size stack array, and heap arrays (`gdk_display_map_keyval`/
  `map_keycode`, `gtk_gesture_stylus_get_backlog`,
  `pango_layout_get_log_attrs`, `gdk_event_get_history`, the Gsk
  gradient/text node getters, `gtk_print_settings_get_page_ranges`)
  adopted *interior* pointers of a block the stub freed or the callee
  owned — a use-after-free per element plus finalizers freeing memory
  they did not own. The element conversion now applies the same
  copy-before-adopt rule. Relatedly,
  `gdk_texture_downloader_download_bytes_with_planes`'s `gsize[4]`
  arrays read back sizes, not slot addresses.
- **Transfer-full `char*` returns and out-parameters are freed once copied**
  (85 sites). Every whole-buffer read of a `GtkTextBuffer` leaked its C
  string — ~1 MB per read of a 1 MB buffer, unreclaimable — as did
  `get_slice`, the `GtkTextIter` text getters, and every other owned string
  return.
- **Ref-counted non-GObject fundamentals get their own ref/unref.**
  `GtkExpression`, `GskRenderNode` and `GdkEvent` (plus their ~50 subclasses
  and `GtkParamSpecExpression`) are not GObjects; wrapping them through the
  GObject helpers made every finalization an invalid
  `g_object_unref(G_OBJECT(...))` cast plus a leak, and borrowed returns
  took an invalid `g_object_ref_sink`. Their wrappers now capture the
  hierarchy root's own unref, and every ref taken on them uses the root's
  own ref function.
- **Transfer-full GObject in-parameters hand the callee its own reference**
  (31 sites, e.g. `gtk_column_view_new`'s model): the callee consumed the
  wrapper's only reference while the finalizer dropped it again.
- **Borrowed GObject returns take `g_object_ref`, not `g_object_ref_sink`**
  (411 sites): on a floating object, `ref_sink` *claims* the float instead
  of adding a reference, so the wrapper's finalizer would destroy an object
  its real owner still holds. Constructors now sink **only** for classes
  descending from `GInitiallyUnowned` — the one family with floating
  references — instead of trusting GIR transfer annotations
  (`gsk_fill_node_new` and friends are annotated transfer-none but return
  owned references).
- **Borrowed `GBytes` returns take a reference** (6 sites); `Val_GBytes`
  adopts, so a borrowed pointer was an unbalanced unref.
- **`gtk_drop_down_get_selected_item` (and 8 sibling `gpointer` getters)
  return the `option` their `.mli` always promised** — previously a bare
  custom block where `Some`/`None` was declared, and an exception on NULL.
  `gtk_expression_evaluate`/`bind` likewise unwrap their *optional*
  `gpointer` instance argument instead of segfaulting on `Some`.
- **`Gobject.unref`, `Gobject.ref_` and `Gobject.run_dispose` are exposed**
  for deliberate teardown in tests and for balancing explicit references.

### Generator (gir_gen)

- New override actions: `(nullable ...)`, correcting a missing GIR
  `nullable="1"`, and `(return-aliases-instance)`. A qualifier written on a
  component kind it does nothing on — `(nullable ...)` on a constructor,
  signal, enum member or record field, a named target on a property's
  `(nullable)`, `(return-aliases-instance)` on anything but a method — is now a
  parse error rather than a silent no-op.
- Cross-namespace references now carry whether a record's converter copies
  (`value_like`), so out-parameter ownership decisions are correct across
  namespaces; a table of ref-counted fundamentals
  (`refcounted_fundamentals.ml`) resolves every class through its ancestry;
  `class_hierarchy.ml` gates constructor sinking on `GInitiallyUnowned`
  descent. The regenerated tree's `.c` files are byte-identical to generator
  output again; `docs/dev-notes.md` records the two ML-side divergences that
  remain.

## [0.1~preview2] — 2026-06-24

Completes **Milestone 2 (signal handling with parameters)** and brings broad
ownership/memory-safety hardening across the generated bindings.

### Features

- **Signal handling with parameters** — Layer 1 free functions plus Layer 2
  method forwarders for signals carrying primitive, enum, bitfield, and
  GObject class/interface parameters; boolean return values supported.
  Approximately 225 of 346 GTK signals are now generated.
- **GValue marshalling** — new generic C wrappers for `int64`, `variant`,
  `enum`, `flags`, and `boxed` GValues, plus pure-OCaml enum/bitfield decoders
  emitted into per-namespace `<ns>_enums.ml` modules.
- **GLib.Error mapping** — `GError.t` reimplemented as a custom block exposing
  a `GLib.Error` type; GError-returning methods now surface errors as OCaml
  exceptions/Results.
- **GObject identity** — pointer-identity equality, hashing, and a
  `Gobject.same` primitive.
- **Boxed record ownership** — GType-aware record finalizers dispatching
  `g_boxed_free`, a runtime value-kinds registry for discriminating FFI
  blocks, and suppression of redundant `_copy`/`_free`/`_unref` methods on
  record entities.
- **Nullable handling** — nullable length-linked array out-parameters wrapped
  in `option`; nullable GObject signal parameters emit `option` types.

### Generator (gir_gen)

- Split into a **standalone dune project**; no longer a runtime or build-time
  dependency of `ocgtk` (bindings ship pre-generated).
- Signal generation rewritten as a pure-data API: per-layer signal callback
  types with L2 wrapping of GObject params/returns; class-generation type
  resolution simplified; cyclic dependency edges absorbed via existing SCC algorithm.
- Consolidated copy/free/unref filtering and replaced ad-hoc record-kind
  booleans with a required `entity_kind` ADT.

### Infrastructure

- **Signal-corpus regression baselines** — coverage computation and baseline
  snapshots across all seven non-Cairo namespaces.
- **conf-gtk4** — simplified to MSYS2-native `depexts`, removed cross-compile
  `host-arch`/`conf-mingw` dependencies, and added an `available` constraint;
  Windows builds validated via setup-ocaml MSYS2 environment.
- Broad test-suite remediation (split `test_gir_gen` stanzas, migrated legacy
  helpers to a shared type factory, disabled-platform cleanup).

### Limitations carried forward

Signals with boxed record parameters (TextIter, RGBA, …), GArray, or callback
parameters are still skipped (~121 GTK signals). No callback parameter
marshalling; no generated API documentation.

[0.1~preview2]: https://github.com/chris-armstrong/ocgtk/releases/tag/v0.1-preview2

## [0.1~preview1] — 2026-04-15

Completes **Milestone 1 (cross-namespace type resolution)** and delivers
initial class-based APIs, interface support, and core GLib/GObject type
mappings, plus full multi-distro CI.

### Features

- **9 generated namespace libraries** — Cairo, Gio, Gdk, Graphene, GdkPixbuf,
  Pango, PangoCairo, Gsk, Gtk, with ~4,952 generated methods total.
- **Cross-namespace type resolution** — per-namespace reference files plus
  `<ns>_decls.h` headers; cross-namespace enums, bitfields, and class
  references resolved at codegen time.
- **Layer 1 / Layer 2 APIs** — module-based L1 and class-based L2; a
  contravariant `Gobject.obj` enabling safe `:>` upcasts.
- **GList / GSList** — list iterators for primitive, record, class, and
  interface element types.
- **Interface support** — L2 class types with inherited interface methods;
  interface-typed method parameters and returns; cross-namespace
  `implements` detection.
- **Throwing constructors** — Result-returning constructors for fallible
  GObject construction.
- **Type mappings** — `GLib.Bytes`, `GVariant` / `GVariantType`,
  `GObject.Object` / `InitiallyUnowned`, bounded integer wrappers (e.g.
  `Gsize`, `UInt64`), and GLib/GObject primitive integer types.
- **Override system** — extensible GIR overrides with cross-namespace version
  guards; GTK and Pango compile-time/runtime versions exposed to OCaml.

### Infrastructure

- **Release-verification CI** — build + test matrix across Ubuntu 22.04 /
  24.04, Debian 12, Fedora 40/43, CentOS Stream 9, openSUSE Leap 15.6, macOS:
  triggered on `v*` tags.
- Added `integers` (≥ 0.8.0) and `dune-configurator` dependencies;
  `conf-gtk4` `depexts` for Debian/Fedora/CentOS/openSUSE/Arch/Alpine/macOS/
  MSYS2/FreeBSD.
- Calculator and form-example applications demonstrating cross-namespace usage
  and signals.

[0.1~preview1]: https://github.com/chris-armstrong/ocgtk/releases/tag/v0.1-preview1
