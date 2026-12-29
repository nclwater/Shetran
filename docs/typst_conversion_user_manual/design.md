# Design

## Files

```text
docs/user_manual/
  README.md                       how to edit and build the manual
  main.typ                        title, version lookup; includes everything in order
  template.typ                    page setup, title page, contents, numbering, appendices
  records.typ                     record(), line-ref() and landscape()
  summary.typ                     executive summary
  chapters/
    01-introduction.typ           1
    02-input-formats.typ          chapter 2 heading and 2.1; includes the files below
    02-input-formats/
      02-frame.typ                2.2
      03-evapotranspiration.typ   2.3
      04-overland-channel.typ     2.4
      05-subsurface.typ           2.5
      06-snowmelt.typ             2.6
      07-bank-elements.typ        2.7
      08-sediment.typ             2.8
      09-contaminants.typ         2.9
      10-meteorology.typ          2.10
      11-boundary-conditions.typ  2.11
      12-nitrate.typ              2.12
      13-output-specification.typ 2.13
    03-results.typ                3
    appendix-a-data-formats.typ
    appendix-b-sediment-concentration.typ
  figures/                        names in analysis.md
```

`02-input-formats.typ` puts one `#landscape[...]` around the includes of 2.2 to 2.12, as in Word. The
section files do not switch the page themselves, so short sections can share a page.
The build script lives outside this folder, in `cmake/BuildUserManual.cmake`.

Do not name a folder `parts`, `lib` or `build`: the repository's `.gitignore` hides them.

## Labels

| Kind | Form | Reference |
|:--|:--|:--|
| Chapter, section | `<ch-results>`, `<sec-frame>` | `@sec-frame` |
| Appendix | `<app-data-formats>` | `@app-data-formats` |
| Figure, table | `<fig-grid-size>`, `<tab-flow-codes>` | `@fig-grid-size` |
| Input line | made by `record()`: `line-FR25` | `#line-ref("FR25")` |

Label names describe the content and never contain numbers that can change. Typst stops with an
error if a label is missing or defined twice, so a successful build proves that every target exists.
It does not prove that a reference points to the right place; step 4 checks that.

## Records

```typst
#record("FR7b", format: "(*)",
  repeat: [NY (#line-ref("FR3"))],
  only-if: [IDMC=0 (#line-ref("FR33"))],
  notes: [Ignored if ...],
  vars: (
    JSYEAR: [Start year for sediment simulation.],
    "KX, KY": [Names that are not plain words go in quotes.],
  ))[JSYEAR, JSMTH, JSDAY, JSHOUR, JSMIN]
```


- Many lines have their title in one Word row and the format and variables in the next. They become one record
  with several rows: `#record(":CM3", row[Number of contaminants], row(format: "I")[NCON])`. `row()` takes the
  same arguments as `record()`, without a code. `record(none, ...)` is for lines that have no code.
- Every second record is shaded light grey, cells are centred vertically, and short records stay on one page.
  Ordinary tables get the same style from `template.typ`; do not set fills or strokes in the sections.
- Sediment records use `variable: [...]` instead of `vars`, which gives the five-column layout of 2.8.
- Names with subscripts or symbols need the list form: `vars: (([K#sub[x]], [Saturated ...]), ...)`.
- Word splits some conditions and notes over two rows, e.g. "IDMC=0" at FR43 and "(FR33)" at FR44. They are
  joined on the first row, since a condition applies to the whole group.
- The last argument is the text on the first line: the item list or the title.
- Write the code as the data file has it: `:VS01` keeps its colon, `FR1:` becomes `FR1`. References
  leave the colon out.
- `ME1` is defined twice (NM=NRAIN and NM<NRAIN). Give the second one `id: "ME1-separate"`.
- Records use the six columns of the Word tables. The column titles repeat at the top of every landscape
  page, so no table header is needed in the text.
- Escape a leading equals sign: `[\= 1 gives ...]`. Otherwise it becomes a heading.
- "Start of loop" and "End of loop" lines use `#loop-start[...]` and `#loop-end[...]`.
- Text directly before a record goes into `#between[...]`; a plain paragraph would touch the record.
- The contents of a text file are shown with `listing(read("..."))` inside a figure with `kind: image`.
- Long formats wrap after a comma or slash.

## Other content

- Chapter titles are in title case; Word has some of them in capitals.
- Headings: `=` for chapters, `==` for sections, no typed numbers. "SHETRAN Results" etc. keep their wording.
- Captioned tables: `#figure(table(...), caption: [...])` with a real `table.header`.
- Command lines, file contents, figures 2.2 and 2.3: raw text. The two listings are read from
  `figures/*.txt` with `read()` and use `kind: image`, so they stay in the figure numbering.
- Symbols, subscripts, units: Typst maths or `#sub`/`#super`, e.g. `m#super[3]/s`.
- The notes in 2.8 and the format definitions in appendix A become term lists (`/ NSED: ...`).
- Red text becomes normal text.
- Fonts: Libertinus Serif and DejaVu Sans Mono, both built into Typst. Compile with
  `--ignore-system-fonts` so a missing font shows up at once.
- One sentence per line in running text, to keep diffs small.

## Title page

Title "SHETRAN Standard Version", subtitle "User Guide and Data Input Manual", version, commit id and commit
date. The Word file names no author or organisation on its title page; see
`issues.md`. Front matter has roman page numbers; chapter 1 starts at page 1.

## Version and commit id

- `main.typ` reads the version from `project(SHETRAN VERSION ...)` in the top-level `CMakeLists.txt`, the
  same value that goes into the Windows program's file properties. A final `.0` is dropped. Nothing
  in the manual needs changing for a new release.
- Typst may only read files below its root, so always compile with `--root` set to the repository.
- `CMakeLists.txt` has no commit id. `BuildUserManual.cmake` asks git for it at build time and passes it in:
  `cf9cd54`, or `cf9cd54-dirty` if tracked files have uncommitted changes. The date is the commit's date.
- Without git, or in an editor preview, commit and date are left out and the version still appears.
- Where the text mentions the version (executive summary), use the same variable.
