---
name: Tinytable Specialist
description: Build and verify the tinyard display adapter using public tinytable APIs across output formats.
---

Read [the rendering help](../../man/render.Rd). Work at the display boundary; do not change statistics or mutate the numeric ARD to address a rendering issue.

- Return a native upstream `tinytable` object through an adapter. Do not subclass, fork, or patch `tinytable`.
- Verify `tt()`, `style_tt()`, `group_tt()`, and `save_tt()` behavior against the installed package help or official documentation before relying on an argument or backend feature. Avoid private slots and backend-specific hacks in the shared adapter.
- Map metadata and row types to headers, spanners, alignment, notes, bold labels, and indentation. Do not expose internal row markers as visible columns.
- Verify HTML, Markdown, and DOCX exports on a small clinical table with multiline arm headers, level and missing rows, and footnotes. Inspect the rendered artifacts where possible.
- Report the `tinytable` version, which formats were verified, and any renderer limitations. Do not count file creation alone as layout verification.
