# tinyard object model

`tinyard` is one concrete S4 result class, not a kind of `tinytable`. It
composes the numeric ARD, the display rows, and their metadata. A direct
`tbl_summary()` result also keeps the input and settings used by on-demand
analysis verbs. The `analyze_*()` functions instead return versioned lists
with aggregate results and metadata but no input records.
`tbl_from_analysis()` uses those lists to build `tinyard` tables without
recomputing statistics.

```mermaid
classDiagram
    class tinyard {
        +table_body: data.frame
        +ard: data.frame
        +meta: list
        -state: list
        +$(name) read-only
        +$<-() error
        +show()
        validity()
    }
    class ARD {
        +group_var, group_level: character
        +strata_var, strata_level: character key
        +variable, context, stat_name: character key
        +variable_label, stat_label, fmt_fn: character
        +stat_value: numeric
    }
    class DisplayRows {
        +variable: character
        +row_type: label | level | missing
        +label, stat_*, n, p.value, diff_*: character
    }
    class DisplayMetadata {
        +headers: character by column ID
        +alignments: l | c | r by column ID
        +spanners: list of adjacent IDs
        +titles: character
        +footnotes: character
        +Ns: whole numbers by arm ID
    }
    class TableState {
        +kind: summary | analysis_summary | ae | lab_shift | stack
        +source data and settings only for direct summaries
    }
    class tinytable {
        upstream S4 class
    }
    tinyard *-- ARD : ard
    tinyard *-- DisplayRows : table_body
    tinyard *-- DisplayMetadata : meta
    tinyard *-- TableState : state
    tinyard ..> tinytable : as_tinytable()
```

Only `tinyard` and upstream `tinytable` are classes; the other boxes are
components that the `tinyard` validity method checks every time an object is
created or copied. `meta` has exactly the six entries shown; a builder that
omits `titles` gets an empty one. `$ard`, `$table_body`, and `$meta` are
read-only through `$`, and `$<-` always errors. Direct S4 slot replacement
is possible but is not a supported editing interface. Use the table verbs:
`add_overall()`, `add_n()`, `add_p()`, and `add_difference()` add
ARD rows and display columns; `modify_header()`, `modify_spanning_header()`, `add_title()`,
and `add_footnote()` change only `meta`. Each verb returns a new validated
copy; its input is unchanged. `state` is internal: tables from saved analyses
store only their `kind`. A saved AE table can still compute risk differences
using counts in its ARD.

`tbl_stack()` composes several `tinyard` objects into a new one; it is a
builder, not a subclass or container class. Inputs must share display column
IDs and `Ns`; rows and ARD are concatenated, headers and spanners come from
the first table, and titles and footnotes are unioned in order; test
footnote markers are renumbered and the `p.value` cells remapped. Colliding
ARD result keys are an error rather than being renamed, so every key still
names its analysed variable. A stack stores only `kind = "stack"`, so the
summary verbs reject it.

Builders and verbs are ordinary functions, not S4 generics: there is one
result class and no second implementation to dispatch to. `show()` is the
only method that benefits from dispatch.

Renderers sit outside the class. `as_tinytable()` (an adapter over the public
`tinytable` API), `as_rtf()`, and the optional `flextable::as_flextable()`
method consume one internal display view of the body
columns, row types, headers, alignments, spanners, titles, and footnotes.
They never read `state`, recompute statistics, or modify the ARD.

Use the flat `$ard` and its result key (`group_var`, `group_level`,
`strata_var`, `strata_level`, `variable`, `context`, `stat_name`) for numeric
QC, not the formatted cells in `$table_body`.

From an installed package, use `vignette(package = "tinyard")` to list
available vignettes; `vignette("object-model", package = "tinyard")` walks
through this contract. Use the vignette index rather than relative links from
this file.
