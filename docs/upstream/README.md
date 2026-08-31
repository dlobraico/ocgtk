# Upstream engagement status

Upstream: https://github.com/chris-armstrong/ocgtk. This fork
(https://github.com/dlobraico/ocgtk) tracks it; the `bonsai-gtk` branch
is what the consuming applications pin.

## Withdrawn: the six draft PRs (2026-08-31)

Upstream engagement is **paused**. The six draft PRs opened from this
fork — [#173](https://github.com/chris-armstrong/ocgtk/pull/173)
(closure-marshal GC safety), [#174](https://github.com/chris-armstrong/ocgtk/pull/174)
(GObject ownership in generated stubs), [#175](https://github.com/chris-armstrong/ocgtk/pull/175)
(gir_gen ownership fixes), [#176](https://github.com/chris-armstrong/ocgtk/pull/176)
(floating-GVariant use-after-free in SimpleAction),
[#177](https://github.com/chris-armstrong/ocgtk/pull/177)
(Glib_bytes.of_bigstring + GBytes memory accounting) and
[#178](https://github.com/chris-armstrong/ocgtk/pull/178)
(Style_display.add_provider_for_default_display) — **were closed on
2026-08-31 without merging.**

The topic branches behind them remain on this fork, each a single
scrubbed commit cherry-picked onto `upstream/main`, ready to be
reopened or resubmitted if engagement resumes:

| Theme | Topic branch | Scrubbed head |
|-------|--------------|---------------|
| closure-marshal GC safety | `upstream/closure-gc` | `aecc35e6` |
| GObject ownership in generated stubs | `upstream/gobject-ownership` | `4ae6698c` |
| gir_gen ownership fixes | `upstream/gir-gen-ownership` | `c63a3a42` |
| floating-GVariant UAF in SimpleAction | `upstream/simple-action-variant` | `c1d91606` |
| Glib_bytes.of_bigstring + GBytes accounting | `upstream/glib-bytes` | `79aa24e1` |
| Style_display.add_provider_for_default_display | `upstream/style-display` | `a80c3dda` |

The `m2-bindings` commits and this round's `r2-bindings` commits have no
topic branches or PRs; if engagement resumes they need the same
cherry-pick-and-scrub treatment (and the scrub grep re-run — several
commits edit generated files whose diff context used to carry
`score-library-*` comments; the round-2 regeneration removed those
comments from the tree).

The consuming repository's `docs/upstream/README.md` (in bonsai_gtk)
holds the fuller per-PR history and drafts.
