(overrides
  (library "Gtk")

  ;; GIR doesn't tag these two members with a `version` attribute even though
  ;; they postdate the enum's baseline (confirmed via GTK gitlab source
  ;; history: builder_trace landed in gtkdebug.h in the 4.18.0 cycle, dial
  ;; landed in gtkpadcontroller.h in the 4.20.0 cycle).
  (bitfield DebugFlags
     (member builder_trace (version "4.18"))
     )
  (enumeration PadActionType
     (member dial (version "4.20"))
     )

  ;; Migrated from exclude_list.ml should_skip_class skip_list
  (class PrintJob (ignore))
  (class PrintUnixDialog (ignore))
  (class PageSetupUnixDialog (ignore))
  (class Printer (ignore))
  ;; PrintCapabilities (bitfield) and License (enum) were never generated on main
  ;; (they were skipped at parse time by is_platform_specific_type guard)
  (bitfield PrintCapabilities (ignore))
  (enumeration License (ignore))

  ;; PrintBackend is an internal GTK type not in public headers
  (record PrintBackend (ignore))

  ;; Migrated from filtering.ml property_exclude_list
  (class IconPaintable
    (property is-symbolic (ignore))
  )

  ;; text-transform uses PangoTextTransform (Pango >= 1.50). The GTK version
  ;; guard (#if GTK_CHECK_VERSION(4,6,0)) is not sufficient because CentOS 9
  ;; ships GTK >= 4.6 with Pango < 1.50. Use a cross-namespace pango version
  ;; guard so the stub is compiled only when Pango 1.50+ is available.
  (class TextTag
    (property text-transform (version (pango "1.50")))
  )

  ;; Migrated from exclude_list.ml variadic_function_exclude_list
  ;; These are class methods (matched by GIR method name, not c_identifier)
  (class TextBuffer
    (method insert_with_tags (ignore))
    (method insert_with_tags_by_name (ignore))
    (method create_tag (ignore))
  )

  ;; Migrated from exclude_list.ml function_exclude_list
  ;; gtk_tree_model_filter_get_virtual_root not present in GTK 4.0 GIR —
  ;; this entry will produce a warning but is kept for documentation
  ;; (function gtk_tree_model_filter_get_virtual_root (ignore))

  ;; The *_value variants of these accessible methods take parallel arrays of
  ;; enum values and GValues. The C stub generator does not yet support arrays
  ;; of enum values (the macro expansion produces invalid C), so skip them.
  ;; The non-_value variants (update_state, update_relation, update_property)
  ;; are variadic and already skipped via the variadic filter.
  (interface Accessible
    (method update_state_value (ignore))
    (method update_relation_value (ignore))
    (method update_property_value (ignore))
  )

  ;; ------------------------------------------------------------------
  ;; Missing nullable annotations
  ;;
  ;; Each of these is a C entry point that documents NULL as meaningful and
  ;; whose GIR simply does not say so, which left the generator emitting
  ;; `string` where the API is `string option`. The generator itself is
  ;; right -- it honours nullable="1" wherever the GIR carries it -- so the
  ;; correction belongs here, where it survives regeneration, rather than in
  ;; a hand-patched stub.
  ;; ------------------------------------------------------------------

  ;; gtk_widget_set_name(widget, NULL) resets the widget to having no name of
  ;; its own: gtk_widget_get_name then answers the class name (G_OBJECT_TYPE_NAME)
  ;; rather than the empty string, and the CSS matcher distinguishes the two --
  ;; `#""` is not a selector, and a widget named "" is still a named widget. A
  ;; caller that wants to *unset* a name it set earlier had no way to say so.
  (class Widget
    (method set_name (nullable name))
  )

  ;; gtk_stack_page_set_title(page, NULL) leaves the page with no title, which a
  ;; GtkStackSwitcher renders as no button at all; "" gives it a blank button
  ;; that is still clickable. The getter is already annotated
  ;; (gtk_stack_page_get_title returns nullable="1"), so the pair was
  ;; asymmetric: a title read back as None could not be written back.
  (class StackPage
    (method set_title (nullable setting))
  )

  ;; GtkPasswordEntry:placeholder-text carries default-value="NULL" and no
  ;; nullable flag, so the generated getter is a *crash* rather than a wrong
  ;; answer: gtk_password_entry_get_placeholder_text returns NULL when the
  ;; placeholder is unset (which is its default) and the stub hands that
  ;; straight to caml_copy_string. GtkEntry and GtkSearchEntry have the same
  ;; property correctly annotated, so the three entry kinds could not share a
  ;; rule. One (nullable) covers both accessors -- a property has a single
  ;; type, and it is what the getter returns and what the setter takes.
  (class PasswordEntry
    (property placeholder-text (nullable))
  )
)
