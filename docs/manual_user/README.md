# SHETRAN user manual

The manual is written in [Typst](https://typst.app/docs/): plain text files that are compiled to a PDF.
Any text editor will do; VS Code with the Tinymist extension shows a live preview.

## Build the PDF

From the repository root:

```
build.bat --manual-only        (Windows)
./build.sh --manual-only       (Linux)
```

The result is `build/manual/shetran_user_guide.pdf`. While editing, this is quicker, as it rebuilds
at every save:

```
typst watch --ignore-system-fonts --root . docs/user_manual/main.typ manual.pdf
```

`--root .` is needed because the manual reads its version from `CMakeLists.txt`
(`project(SHETRAN VERSION ...)`). Change it there for a new release, nowhere else. The commit id on the
title page is added by the build scripts.

## Files

| File | Contents |
|:--|:--|
| `main.typ` | Puts everything together, in order |
| `summary.typ` | Executive summary |
| `chapters/` | The text. Chapter 2 has one file per section in `chapters/02-input-formats/` |
| `figures/` | Images, and the two text files shown as Figures 2.2 and 2.3 |
| `template.typ` | Title page, contents, page layout, table style |
| `records.typ` | How input lines are laid out and linked |

## Text

| To get | Write |
|:--|:--|
| Heading of a section, subsection | `== Snowmelt Module`, `=== Precipitation data` |
| Bold, italic, code | `*bold*`, `_italic_`, `` `code` `` |
| m³, K with subscript x | `m#super[3]`, `K#sub[x]` |
| Line break within a paragraph | `\` at the end of the line |
| The characters `*` `_` `#` `<` `@` `$` | a backslash before them: `\*` |
| "= 1 gives ..." at the start of a text | `\= 1 gives ...`; otherwise it becomes a heading |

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
