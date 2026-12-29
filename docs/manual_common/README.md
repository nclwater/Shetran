# SHETRAN manuals

There are four manuals. Each has its own folder and becomes one PDF:

| Folder | Manual | PDF in `build/manual/` |
|:--|:--|:--|
| `docs/manual_user` | User Guide and Data Input Manual | `shetran_user_guide.pdf` |
| `docs/manual_setup` | Setting up a Catchment Model | `shetran_setup_guide.pdf` |
| `docs/manual_theory` | Equations and Algorithms | `shetran_theory_manual.pdf` |
| `docs/manual_developer` | Developer Guide | `shetran_developer_guide.pdf` |

This folder, `docs/manual_common`, contains what they share. The manuals are written in [Typst](https://typst.app/docs/): plain text files that are compiled to a PDF.
Any text editor will do; VS Code with the Tinymist extension shows a live preview.

## Build the PDFs

From the repository root:

```
build.bat --manual-only        (Windows)
./build.sh --manual-only       (Linux)
```

This always builds all four, because they refer to each other. While editing, this is quicker, as it rebuilds
at every save:

```
typst watch --ignore-system-fonts --root . docs/manual_user/main.typ manual.pdf
```

References to the other manuals then show only the name of the label.

`--root .` is needed because the manuals read their version from `CMakeLists.txt`
(`project(SHETRAN VERSION ...)`). Change it there for a new release, nowhere else. The commit id on the
title page is added by the build scripts.

## Files

In the folder of a manual:

| File | Contents |
|:--|:--|
| `main.typ` | Title, authors and the chapters in their order |
| `summary.typ` | Text before the contents |
| `chapters/` | The text. Chapter 2 of the user guide has one file per section in `chapters/02-input-formats/` |
| `figures/` | Images, and drawings as Typst files |

In `docs/manual_common`:

| File | Contents |
|:--|:--|
| `template.typ` | Title page, contents, page layout, table style |
| `records.typ` | How input lines are laid out and linked (user guide) |
| `boxes.typ` | Warning, source and changelog boxes, lists of symbols, units, long tables |
| `links.typ` | References from one manual to another |
| `drawing.typ` | Helpers for drawings |
| `references.bib` | Literature of all manuals, in the style Harvard (Newcastle University) |
| `version.typ` | Reads the version from `CMakeLists.txt` |

## Text

| To get | Write |
|:--|:--|
| Heading of a section, subsection | `== Snowmelt Module`, `=== Precipitation data` |
| Bold, italic, code | `*bold*`, `_italic_`, `` `code` `` |
| m³, K with subscript x | `m#super[3]`, `K#sub[x]` |
| Line break within a paragraph | `\` at the end of the line |
| The characters `*` `_` `#` `<` `@` `$` | a backslash before them: `\*` |
| "= 1 gives ..." at the start of a text | `\= 1 gives ...`; otherwise it becomes a heading |

## Tables

- Centre a column if all its entries are single words, numbers or symbols; align the others to the left: `align: (center, left)`.
- If several rows belong to the same item, join their first cells: `table.cell(rowspan: 3)[Land cover]`.
- Put a table that may be longer than a page into `#long-table[...]`.

## Equations, boxes and literature

| To get | Write |
|:--|:--|
| Equation with a number | `$ h = psi + z $ <eq-head>`; refer to it with `@eq-head` |
| Meaning of the symbols | `#symbols[ / $h$: hydraulic head (m) ]`, one line for each |
| Unit | `#unit("kg m^-2 s^-1")` |
| Citation | `@shaw1994` for "(Shaw, 1994)", `#cite(<shaw1994>, form: "prose")` for "Shaw (1994)" |
| Source of a chapter | `#source-note(<lukey1995>)[...]` |
| Difference between text and program | `#code-warning(source: "SMmod.f90, SM")[Melting starts at 2 °C.]` |
| Change of the program | `#changelog(("cd2002e", "2026-12-23", [Level above the table: error 1074]))` |

The source code decides. If a text from a report differs from it, correct small things; for a different equation,
threshold, unit or default use a warning box. When the code changes, search for its file name in the boxes:
`grep -rn "code-warning" docs/manual_*`. The evidence for each box is in `docs/typst_conversion/code_check.md`.

When a change of the program changes what a manual says, correct the text and add a line to the changelog box below it,
or a new box at the end of the section or below the input line. Each line has the commit, its date and a few words, oldest first.
The text itself describes the current program and does not repeat the history.

## Input lines

Each line of an input file is one `record`:

```typst
#record("SM6", format: "(3F7.5)", only-if: [MSM=2 (#line-ref("SM4"))],
  vars: (
    ZO: [Aerodynamic roughness of snow.],
    ZD: [Zero plane displacement.],
  ))[ZO, ZD]
```

The text in the last brackets is the list of items as read by the program. All other parts are optional:
`format`, `repeat` (repeat count), `only-if` (data only required if), `notes` and `vars` (the variables with their
descriptions). If a name is not a plain word, put it in quotes: `"CK, CB": [...]`.

A code that covers several lines in the file has one `row` for each:

```typst
#record(":CM11",
  row[Numbers and bottom cell numbers for those columns],
  row(format: "I", repeat: [NCLBND (#line-ref("CM9"))], only-if: [NCLBND \> 0])[NCL, NCOLMB(NCL)],
)
```

- In section 2.8, `variable: [...]` gives the "Variable name" column in place of repeat count and notes.
- `#between[...]` is for text between two records, `#loop-start[...]` and `#loop-end[...]` for loops.
- Each code can be used only once. For a second one add `id:`, as for `ME1` in the meteorology section.
- To see the input lines of a file you want to change, search for the code, e.g. `"SM6"`.

## References

Never type a number for a table, figure or section; refer to its label, and the number follows by itself.

| Refer to | Write |
|:--|:--|
| Input line SM4 | `#line-ref("SM4")` (without colon) |
| Input line, from another manual | `#input-line("SM4")` |
| Section of another manual | `#manual-ref("theory", "ch-snowmelt")` |
| Table, figure, section, appendix | `@tab-flow-codes`, `@fig-grid-size`, `@sec-frame`, `@app-data-formats` |

The label is written in angle brackets after the thing it names:

```typst
== Frame Module <sec-frame>

#figure(
  image("../figures/rundata-file-dialog.png", width: 11cm),
  caption: [File select window],
) <fig-rundata-dialog>
```

If a reference has no target, the PDF is not built and the error names the missing label. To get a PDF all the same,
add `--input draft=1`: missing input lines are then shown in red.
