# tinyard object model

`tinyard` has two layers. The analysis layer is a set of `ard_*()`
functions that return a flat numeric Analysis Results Data (ARD)
`data.frame`. The display layer is one concrete S4 result class,
`tinyard`, built from an ARD by `tbl_*()` functions without recomputing
statistics or reading input records. `tinyard` is not a kind of
`tinytable`; renderers convert it.

## Compute, display, render

```mermaid
flowchart LR
    data[("ADaM data.frame")]
    fit[("lm / glm fit")]
    precomputed[("Precomputed statistics")]
    subgraph compute["Compute: ard_*() returns an ARD data.frame"]
        ard_summary["ard_summary()"]
        ard_disposition["ard_disposition()"]
        ard_ae["ard_ae()"]
        ard_lab_shift["ard_lab_shift()"]
        ard_ancova["ard_ancova()"]
        ard_model["ard_model()"]
        ard_person_time["ard_person_time()"]
        blocks["ard_continuous(), ard_categorical()"]
        ard_custom["ard_custom()"]
    end
    subgraph display["Display: returns a tinyard"]
        tbl_summary["tbl_summary()"]
        tbl_disposition["tbl_disposition()"]
        tbl_ae["tbl_ae()"]
        tbl_lab_shift["tbl_lab_shift()"]
        tbl_ancova["tbl_ancova()"]
        tbl_model["tbl_model()"]
        tbl_person_time["tbl_person_time()"]
        tbl_from_ard["tbl_from_ard(ard, rows, cells)"]
        tbl_listing["tbl_listing(data, group_by, sort, na_str)"]
    end
    subgraph render["Render"]
        as_tinytable["as_tinytable()"]
        as_rtf["as_rtf()"]
        as_flextable["flextable::as_flextable()"]
    end
    data --> ard_summary --> tbl_summary
    data --> ard_disposition --> tbl_disposition
    data --> ard_ae --> tbl_ae
    data --> ard_lab_shift --> tbl_lab_shift
    data --> ard_ancova --> tbl_ancova
    fit --> ard_model --> tbl_model
    data --> ard_person_time --> tbl_person_time
    data --> blocks --> tbl_from_ard
    data --> tbl_listing
    precomputed --> ard_custom --> tbl_from_ard
    tbl_ancova -.->|built on| tbl_from_ard
    tbl_disposition -.->|built on| tbl_from_ard
    tbl_model -.->|built on| tbl_from_ard
    tbl_person_time -.->|built on| tbl_from_ard
    display --> verbs["modify_header(), modify_spanning_header(), add_title(), add_footnote()"]
    verbs --> render
    compute -.->|QC| compare_ard["compare_ard()"]
```

| Compute | Display | Display column IDs |
|---|---|---|
| `ard_summary(data, by, strata, variables, label, type, overall, p, test, n, difference, reference, conf.level, method)` | `tbl_summary(ard, variables, label, statistic, digits, missing, overall, overall_last, p, pvalue_fun, n, difference, difference_digits)` | `n`, `stat_0`, `stat_j`, `p.value`, `diff_j` |
| `ard_disposition(data, by, strata, subject, status, reason, reason_for, flags, overall)` | `tbl_disposition(ard, digits, column_labels)` | `result_j` |
| `ard_ae(data, population, by, strata, subject, soc, pt, sort, grade, difference, reference, conf.level, method, min_pct)` | `tbl_ae(ard, difference, difference_digits, min_pct)` | `stat_j`, `diff_j` |
| `ard_lab_shift(data, population, by, strata, subject, parameter, baseline, post_baseline, breaks, categories, post_rule)` | `tbl_lab_shift(ard)` | `stat_j` |
| `ard_ancova(data, by, strata, response, covariates, reference, describe, weights, conf.level)` | `tbl_ancova(ard, digits, column_labels)` | `result_j` |
| `ard_model(model, conf.level)` | `tbl_model(ard, digits, column_labels)` | `result_j` |
| `ard_person_time(data, population, by, strata, subject, follow_up, follow_up_unit, rate_multiplier, rate_unit, conf.level)` | `tbl_person_time(ard, digits, column_labels)` | `result_j` |
| `ard_continuous()`, `ard_categorical()`, `ard_custom()`, or any valid ARD | `tbl_from_ard(ard, rows, by, column_labels, stub_label, cells)` | `result_j` |

Data producers share one argument order: `data`, then `population` when a
subject-level denominator data set is needed, then `by`, then column-name
arguments (`variables`, `subject`, `response`, ...). `by` defaults to
`NULL` except in `ard_ancova()`, where treatment is the modelled effect.
Fixed-layout `column_labels` accept either column keys (arm/group levels,
or `estimate`, `ci`, `p.value`) or the display column IDs `result_j` used
by `modify_header()`.

A fixed-layout analysis table builder accepts only an ARD from its matching
producer. `tbl_from_ard()` accepts any valid ARD with an explicit layout;
`tbl_listing()` accepts raw records and does not create ARD.
`tbl_disposition()`, `tbl_ancova()`, `tbl_model()`, and `tbl_person_time()` are fixed layouts
built on `tbl_from_ard()` with generated `rows` and `cells`.

## Classes and components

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
        <<data.frame>>
        +groupN, groupN_level: zero or more character pairs
        +strataN, strataN_level: zero or more character pairs
        +variable, context, stat_name: character key
        +variable_label, stat_label, fmt_fn: character
        +stat_value: numeric
    }
    class DesignRows {
        <<rows of ARD>>
        +group: variable design, context design:group
        +group stat_name: order | N | reference
        +order: stat_name order, all group fields missing
        +strata order: context design:strata, stat_name strata_order
        +variables: context design:variable
        +type: stat_name continuous, 1 or 0
    }
    class ResultRows {
        <<rows of ARD>>
        +unrounded statistics, tests, differences
    }
    class DisplayRows {
        +variable: character
        +row_type: label | level | missing
        +label: character
        +one formatted column per display column ID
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
        +kind: summary | ae | lab_shift | custom | stack
        +summary: include, labels, continuous
        +custom: optional cell_map
        +ard_cells: display cell to ARD keys, read by trace_ard()
    }
    class tinytable {
        upstream S4 class
    }
    ARD *-- DesignRows : layout
    ARD *-- ResultRows : results
    tinyard *-- ARD : ard (results only)
    tinyard *-- DisplayRows : table_body
    tinyard *-- DisplayMetadata : meta
    tinyard *-- TableState : state
    tinyard ..> tinytable : as_tinytable()
```

Only `tinyard` and upstream `tinytable` are classes; the other boxes are
components. An ARD is a plain `data.frame` with numbered group pairs,
numbered stratum pairs (both starting at 1), then `variable`,
`variable_label`, `context`, `stat_name`, `stat_label`, `stat_value`, and
`fmt_fn` in that order. `stat_value` is unrounded numeric data; display
metadata is kept in character fields. Save an ARD with `saveRDS()` or
`write_ard_csv()`, combine it with `bind_ard()`, or reconcile it with
`compare_ard()`. Legacy CSVs must be regenerated.

## Design rows

Layout metadata travels inside the ARD as ordinary numeric rows (see the
header of `R/design.R`), so the ARD alone rebuilds its table:

- Group rows (grouped analyses): `variable == "design"`,
  `context == "design:group"`, one set per group (and stratum) with `stat_name` `order` (1..k), `N`, and, when
  the analysis has a comparator, `reference` (1 for the reference group,
  else 0).
- Order rows: `stat_name == "order"` with all group fields missing.
  With `context == "design:variable"` they order variables;
  any other context orders the display rows (`variable`, `context`). Each
  set is numbered 1..k within a stratum, and `stat_label` holds the display
  label.
- Visit order rows (ANCOVA): `variable == "design"`,
  `context == "design:strata"`, `stat_name == "strata_order"`.
- Variable type rows (summaries): `context == "design:variable"`,
  `stat_name == "continuous"`, 1 for a continuous and 0 for a categorical
  variable.

A `tbl_*()` function reads them
for group order, column `N`, reference, row order, and labels; the `ard`
slot of the resulting `tinyard` holds only the displayed result rows,
without design rows.

## Joint groups and strata

`by = c("TRT01A", "SEX")` defines one joint comparison group for each
treatment-by-sex combination. The first `by` column varies slowest and
controls the outer table spanner. Each component has its own numbered
name/level pair; there are no exported `design:by` rows. Pooled rows have
all group fields missing. Across-group tests have the group names set
with all levels missing. A contrast key names only the comparison group;
the numeric reference flag is used to build display headings. Supply one
reference level per `by` column, in `by` order.

`strata` has a different role: `ard_continuous()` and `ard_categorical()`
compute separately within each observed stratum tuple. The numbered
stratum pairs are never folded into the joint group key. Safety,
person-time, and ANCOVA producers analyse each stratum separately too; the
`strata` option of `mantelhaen.test`
is a test-specific setting, not a request for separate ARD strata.
In `tbl_from_ard()`, row and cell selectors use the public pairs; custom
headers for joint groups are unnamed and positional.

```mermaid
flowchart LR
    by["by columns (ordered)"] --> joint["joint group"]
    joint --> groupkey["groupN / groupN_level pairs"]
    strata["strata columns (ordered)"] --> partition["separate results by observed tuple"]
    partition --> stratumkey["strataN / strataN_level pairs"]
    groupkey --> result["ARD result key"]
    stratumkey --> result
```

## The tinyard class

The validity method checks the components every time an object is created
or copied. `meta` has exactly the six entries shown; a builder that omits
`titles` gets an empty one. `$ard`, `$table_body`, and `$meta` are read-only
through `$`, and `$<-` always errors. Direct S4 slot replacement is possible
but is not a supported editing interface.

The display verbs `modify_header()`, `modify_spanning_header()`,
`add_title()`, and `add_footnote()` change only `meta`; each returns a new
validated copy and leaves its input unchanged. Which results appear (overall
column, tests, counts, differences) is decided when calling `ard_*()` and
`tbl_*()`, not by verbs. `state` is internal and holds no input records:
summary tables keep the displayed variables, labels, and types used to
place differences; `tbl_from_ard()` tables have `kind = "custom"`.

`tbl_stack()` composes several `tinyard` objects into a new one; it is a
builder, not a subclass or container class. Inputs must share display column
IDs and `Ns`; rows and ARD are concatenated, headers and spanners come from
the first table, and titles and footnotes are unioned in order; test
footnote markers are renumbered and the `p.value` cells remapped. Colliding
ARD result keys are an error rather than being renamed, so every key still
names its analysed variable. A stack stores only `kind = "stack"`.

Builders and verbs are ordinary functions, not S4 generics: there is one
result class and no second implementation to dispatch to. `show()` is the
only S4 method that benefits from dispatch; `knitr::knit_print()` and
`flextable::as_flextable()` are registered S3 methods.

## Renderers

Renderers sit outside the class. `as_tinytable()` (an adapter over the public
`tinytable` API), `as_rtf()` (native base-R RTF), and the optional
`flextable::as_flextable()` method consume one internal display view of the
body columns, row types, headers, alignments, spanners, titles, and
footnotes. They never read `state`, recompute statistics, or modify the ARD.

## Exported interface

- Compute: `ard_summary()`, `ard_ae()`, `ard_lab_shift()`, `ard_ancova()`,
  `ard_model()`, `ard_person_time()`, `ard_continuous()`,
  `ard_categorical()`, `ard_total_n()`, `ard_missing()`,
  `ard_tabulate_value()`, `ard_strata()`, `binom_interval()`.
- Combine compatible ARDs: `ard_stack()` takes a list; `bind_ard()` takes
  individual ARDs.
- Reshape precomputed results: `ard_custom()`.
- Display: `tbl_summary()`, `tbl_ae()`, `tbl_lab_shift()`, `tbl_ancova()`,
  `tbl_model()`, `tbl_person_time()`, `tbl_from_ard()`, `tbl_stack()`.
- Display raw records: `tbl_listing()` shares the display boundary but has
  an empty `$ard` and does not support `trace_ard()` or `tbl_stack()`.
- Control display rounding: `round5()` and `options(tinyard.round_type)`.
- Display verbs: `modify_header()`, `modify_spanning_header()`,
  `add_title()`, `add_footnote()`.
- Render: `as_tinytable()`, `as_rtf()`, S3 `flextable::as_flextable()` and
  `knitr::knit_print()` methods.
- QC: `compare_ard()`.
- Class: `tinyard` with `$`, `$<-`, and `show()` methods.

Use the flat ARD and its result key (all group and stratum pairs plus
`variable`, `context`, `stat_name`) for numeric QC, not the formatted
cells in `$table_body`.

From an installed package, use `vignette(package = "tinyard")` to list
available vignettes; `vignette("object-model", package = "tinyard")` walks
through this contract. Use the vignette index rather than relative links from
this file.
