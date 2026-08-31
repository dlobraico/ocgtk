# Dev notes: what regeneration must preserve

This is the "re-apply on any vendor re-sync" list that hand-applied
comments in generated files used to point at. It records every way the
committed tree deliberately differs from what
`scripts/generate-bindings.sh` writes, so that anyone regenerating —
after a GIR re-vendor, a generator change, or a vendor re-sync in a
consuming repository — knows exactly what to keep.

## The current contract, in one paragraph

The generated **C** (`ocgtk/src/*/generated/ml_*_gen.c` and
`*_decls.h`) is byte-identical to the generator's output as of the
round-2 regeneration: regenerate it wholesale, take it wholesale. The
generated **OCaml** (`*.ml` / `*.mli` under the same directories) is
NOT: it must not be taken wholesale until the two items below are
resolved. The round-2 procedure was: run the script, then
`git checkout -- 'ocgtk/src/*/generated/*.ml' 'ocgtk/src/*/generated/*.mli'`.

## ML-side divergences a wholesale regeneration would destroy

1. **`gio/generated/{simple_action,gSimple_action}.ml/.mli` carry a
   hand-maintained signature.** `on_activate`'s callback takes
   `parameter:Gvariant.t option` (fork commit `2ed607d2`): GAction's
   "activate" signal carries a NULL GVariant for every parameterless
   action, and the generated non-option type was uninhabited in practice.
   The generator still emits the non-option form; regenerating these
   files reverts the fix and breaks `tests/test_gio_simple_action.ml`.

2. **Doc-comment formatting.** The committed `.ml`/`.mli` were formatted
   by an older ocamlformat than any currently pinned or shipped
   (`gir_gen/.ocamlformat` pins 0.29.0; the dev shells carry a different
   build; `ocgtk/.ocamlformat` pins no version). Regenerating any `.ml`
   under today's toolchain rewraps the doc comments of ~936 files —
   noise that buries real changes. Until the ocamlformat pin is settled
   (a bead of its own), regenerate ML only for files with a semantic
   change, and diff them by hand.

## Stale files the generator no longer writes

The overrides `(ignore)` several classes (GLRenderer, VulkanRenderer,
DesktopAppInfo, the Gio-Unix stream/message/monitor family), so the
generator writes no stubs for them — but their old stub files still sit
in the generated directories, carrying pre-round-2 patterns (a
constructor `g_object_ref_sink`, a borrowed-return sink). None of them
appears in any `dune-generated.inc`; they are never compiled. Deleting
them is safe and would silence sweeps; until then, exclude
not-in-`dune-generated.inc` files from any audit of the generated tree.

## Historical breadcrumbs, removed on purpose

Before round 2, ten generated files carried hand-written comments
("T5 fix round 1 …", `score-library-*` markers) explaining hand-applied
hunks and pointing here. The round-2 regeneration dropped those
comments, and that is correct: every rule they described now lives in
the generator itself (constructor sink gating by GInitiallyUnowned
ancestry, borrowed-return `g_object_ref`, record out-param copy-out,
transfer-full `char*` frees, the ref-counted-fundamentals table), each
with gir_gen tests. The authoritative story is `gir_gen/` plus
`CHANGELOG.md`, not comments inside generated output. Nothing in the
generated C needs re-applying by hand any more.

## Regenerating, step by step

```sh
nix develop <a shell with dune/ocaml>   # bonsai_gtk uses stavekeeper#girgen
./scripts/generate-bindings.sh          # writes references + all namespaces
git checkout -- 'ocgtk/src/*/generated/*.ml' 'ocgtk/src/*/generated/*.mli'
dune build && dune test gir_gen/ && xvfb-run -a dune test ocgtk/
```

Then sweep the regenerated C for the known failure shapes before
trusting it (all should come back clean apart from the dead files noted
above):

```sh
# Adopting wrap of a stack local or array element — only copying
# converters may remain (GtkTextIter, GtkTreeIter, GtkBorder,
# GtkRequisition, GdkRGBA, GskPathPoint, Val_GValue_copy). NOTE: no
# trailing \) in the first pattern — an earlier version of this sweep
# ended in one and could not match array elements (&out1[i]), which is
# exactly how seven memory-unsafe array-out-param stubs hid from it
# (fix round 1, review C1). The second grep catches the array shape on
# any variable name.
grep -rhoE 'Val_[A-Za-z_0-9]+\(&(out|inout|result)[0-9]*(\[i\])?' ocgtk/src/*/generated/*.c | sed 's/(&.*//' | sort -u
grep -rn 'Val_[A-Za-z_0-9]*(&[a-z_0-9]*\[i\])' ocgtk/src/*/generated/*.c
# borrowed-return sinks (dead files only)
grep -rn 'if (result) g_object_ref_sink' ocgtk/src/*/generated/*.c
# GObject calls on ref-counted fundamentals — must be zero
grep -rnE 'g_object_(ref|ref_sink|unref)\((GtkExpression|GskRenderNode|GdkEvent)' ocgtk/src/*/generated/*.c
```

Result at this branch's head, with the corrected patterns: the first
sweep lists only the copying converters named above; the second's only
hit is `ml_border_node_gen.c`'s `Val_GdkRGBA(&result[i])`, and
`Val_GdkRGBA` copies (`copy_GdkRGBA`); the sink and fundamentals sweeps
are clean apart from the dead files.
