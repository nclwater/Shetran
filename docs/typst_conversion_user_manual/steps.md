# Steps

Paths are relative to the repository root. `WORK=build/manual_work` holds temporary files; git ignores
it, and step 1 can recreate it at any time.

## 1. Extract the Word manual

1. Compare the `.doc` checksum with `analysis.md`. If it differs, Steve Birkinshaw has probably edited
   the manual: extract the new version, list the text differences, update `analysis.md`, and carry
   the changes into any section already converted.
2. Use the branch `manual_to_typst`, created by the user from `master` at `cf9cd54`.
3. Convert into `$WORK`: `soffice --headless --convert-to docx` and `--convert-to pdf`, then unzip the
   docx. Run each conversion to completion before starting the next. Add
   `-env:UserInstallation=file://<temporary folder>`, so it also works while the user has LibreOffice open.
4. Run `tools/inventory.py` and compare its output with the checklist in step 3.
5. Write `tools/extract.py`. For each section it writes `$WORK/sections/<nn>.typ`: headings, paragraphs,
   lists and tables in document order, with bold, italic, sub/superscript and symbols kept.
   Input-format rows become draft `record()` calls. Where the number of names and descriptions in a
   row differs, write `// CHECK` with both raw lists instead of guessing.
   Write a leading `=` in a description as `\=`.
   Include each text box once. Pandoc output may be used for running text.
6. Write `tools/compare.py`: it takes the words of one section from the docx XML and from the compiled
   manual (`pdftotext`), and reports words missing or added. Ignore order, heading numbers, page numbers,
   contents lists and repeated table headers.

**Check:** 297 input lines extracted; the text of both text boxes is present; `compare.py` reports
missing words when a line is deliberately deleted from a test copy.

## 2. Template, record function and pilot

1. Copy `prototype/` to the layout in `design.md`; add the title page, contents, lists of tables and
   figures, and the loop lines. Pass the version on to `summary.typ`.
2. Convert two pilot sections: 2.2 Frame (3.03) and 2.8 Sediment (3.10). They cover both table layouts,
   Figure 2.1, Table 2.1 and the term-list notes.
3. Redraw Figure 2.1 as a clean SVG from the PDF page (page 17 of the manual's own numbering).

**Check:** compiles without warnings using `--ignore-system-fonts --root .`; 2.2 and 2.8 are landscape; both pilots pass the section check
of step 3; pages rendered to PNG and looked at.

### 2a. User approval

Show the user the pilot PDF and a sample of the source. Do not convert further sections until the look
and the `record()` form are approved. Record any changes in `design.md`.

## 3. Convert the sections

One section at a time, starting from its draft in `$WORK/sections/`. Keep the wording exactly as in Word,
including errors; add those to `issues.md`. Tick a section only when all of these hold:

- the manual compiles;
- its line codes match the list from `inventory.py`, in the same order;
- `compare.py` reports no unexplained differences;
- no `// CHECK` remains, and each name/description pair was compared with the rendered Word page;
- its rendered pages were looked at.

| Done | Step | Section | Input lines | Notes |
|:--|:--|:--|:--|:--|
| [x] | 3.01 | Summary, 1 Introduction | – | Tables 1.1, 1.2; Figure 1.1 |
| [x] | 3.02 | 2.1 Introduction | – | FR40 and FR42 are named as removed lines: plain text, no link |
| [x] | 3.03 | 2.2 Frame | 48 | Pilot. Table 2.1, Figure 2.1 |
| [x] | 3.04 | 2.3 Evapotranspiration | 18 | Loop ET7–ET18; `BMETDATES` has no line code |
| [x] | 3.05 | 2.4 Overland/channel | 38 | Boundary types 7–11 are subheadings in the text |
| [x] | 3.06 | 2.5.1 Subsurface data (VSD) | 31 | Many symbols and subscripts |
| [x] | 3.07 | 2.5.2 Initial conditions (VSI) | 0 | Has format rows but no line codes |
| [x] | 3.08 | 2.6 Snowmelt | 16 | |
| [x] | 3.09 | 2.7 Bank elements | 8 | Loop over 13 array variables; INTYPE cases |
| [x] | 3.10 | 2.8 Sediment | 20 | Pilot. Five columns; long notes |
| [x] | 3.11 | 2.9 Contaminants | 37 | Code and format in separate rows; loop CM25–CM26 |
| [x] | 3.12 | 2.10 Meteorology | 11 | `ME1` twice; `TA`/`DEL` and `NM` misaligned |
| [x] | 3.13 | 2.11 Boundary conditions | 2 | Table 2.2 |
| [x] | 3.14 | 2.12.1 Nitrogen and carbon | 54 | Mostly seven columns |
| [x] | 3.15 | 2.12.2–2.12.4 Nitrate inputs | 14 | |
| [x] | 3.16 | 2.13 Output specification | – | Tables 2.3–2.5; Figures 2.2, 2.3 as listings |
| [x] | 3.17 | 3.1–3.3 Results | – | Tables 3.1, 3.2; Figures 3.1–3.4 |
| [x] | 3.18 | 3.4 Variables | – | Not styled as a heading in Word; Figures 3.5–3.7 |
| [x] | 3.19 | Appendix A | – | Definitions as term lists |
| [x] | 3.20 | Appendix B | – | One displayed formula |

Commands, from the repository root (`X=build/manual_work/docx/word/document.xml`):

```bash
python3 -I docs/user_manual/plan_typst/tools/extract.py $X build/manual_work/sections
python3 -I docs/user_manual/plan_typst/tools/compare.py . $X 2.3 2.4 docs/user_manual/chapters/02-input-formats/03-evapotranspiration.typ
typst compile --ignore-system-fonts --root . --input draft=1 docs/user_manual/main.typ build/manual_work/draft.pdf
```

With `draft=1`, links to lines that are not converted yet are shown in red instead of stopping the build.
The drafts already contain `line-ref` and `@` references for codes, tables, figures and appendices.

## 4. Internal references

1. Replace every typed "Table x", "Figure x", "Fig. x", "section x", "Appendix x" with a reference.
   Correct the wrong one in 3.1 (2.12 should be 2.13).
2. Replace mentions of input lines with `line-ref`. For ranges, link both ends: FR43–FR47.
   `VS11` in Table 2.2 and similar cells count too.
3. Search the sources for leftovers: a code or "Table/Figure/section" followed by a typed number.
4. Compare each reference with the target the Word text names, not only that it compiles.

**Check:** the search finds only intended plain text (FR40, FR42, codes inside `record()`);
every mention of a line code (about 168) is accounted for.

## 5. Full check

1. `typst eval --root . 'query(figure.where(kind: "input-line")).map(f => str(f.label))' --in docs/user_manual/main.typ`
   returns 297 labels, all different.
2. 9 captioned tables and 11 figures, numbered as in Word (1.1, 1.2, 2.1 ...).
3. Contents list agrees with the headings in the Word file; no entry comes from an unescaped `=`.
   Landscape pages are exactly 2.2 to 2.12.
4. `compare.py` over the whole manual: no unexplained differences.
5. Look at every page of the PDF: cut-off tables, wide code, split records, empty pages, symbols.
6. Click through a sample of links of each kind in the PDF.

**Check:** results of all six points written to the log, including anything not resolved.

## 6. Fix obvious text errors

Work through "Fix" in `issues.md`, in commits separate from the conversion. Move anything that turns out
to need judgement to "Decide". Then give the "Decide" list to the user.

**Check:** every "Fix" item is ticked or moved; the manual compiles.

## 7. Build scripts and CMake target

Follow the existing FORD code in each file.

- Before starting, settle the version item at the top of "Decide" in `issues.md`; until then the title
  page shows 4.7.2.
- Copy `prototype/BuildUserManual.cmake` to `cmake/`. It finds typst, asks git for the commit id and date,
  creates `build/manual`, and gives a clear error if typst is missing.
- `build.sh`, `build.bat`: `--manual` builds the PDF after a successful build, `--manual-only` without
  compiling Fortran. Handle `--manual-only` before the compiler checks, as `--docs-only` does.
  Both call `cmake -P cmake/BuildUserManual.cmake`. Stop if it fails. Update the usage text.
- `CMakeLists.txt`: option `ENABLE_USER_MANUAL` (default `OFF`) and target `user_manual`, next to
  `ENABLE_FORD_DOCS`, calling the same script. It runs at build time, so the commit id is never out of date.
- `build.bat` keeps CRLF line endings.

**Check on Linux:** `./build.sh --manual-only` works from another directory; with `typst` off the `PATH` it
fails with the message; `--docs-only` still builds only the FORD pages; the CMake target builds; the title
page shows the version from `CMakeLists.txt` and the current commit; a changed tracked file adds `-dirty`.
`build.bat` can only be read through here: ask the user to run it on Windows, and log the result.

## 8. Readme and other documents

- `README.md`: user manual section — where the source is, how to build the PDF, that releases include it.
- `COMPILING.md`: Typst as an optional requirement; the new options and CMake option.
- `docs/user_manual/README.md`: file layout, how to add an input line, a figure and a reference, and
  where the version comes from. Written for someone who has used Word until now.
- `CHANGELOG.md`: an entry under the current version.

**Check:** every command in these texts was run as written, apart from the Windows ones.

## 9. Hand over for removal of the Word manual, clean up

1. Confirm that the `.doc` has not changed since step 1, and that step 5 passed.
2. Tell the user that the V4.7 `.doc` can go. **The user deletes it personally; do not run `rm` or `git rm`
   on it.** Then check that nothing in the repository still links to it.
3. Older files in `docs/user_manual/` are the user's and not in git, so deletion is permanent:
   `SHETRAN V4.6 User Guide.docx`, `test.typ`, `test.pdf`, `media/`, `fix_structure_indicators.md`,
   `userguide_test.zip`. **Ask before deleting any of them.** The notes in `docs/ford_merge/` refer to
   `test.typ` by line number.
4. Ask whether to keep this plan folder; `issues.md` may still have open items.

**Check:** the user has confirmed the deletion; `git status` shows only intended changes; the manual builds from a fresh clone.
