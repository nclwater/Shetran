# Analysis of the Word manual

Source: `docs/user_manual/SHETRAN V4.7 User Guide.doc`, last changed in commit `1b11059`.
SHA-256: `d3423d5acaf506054dca6f1f52d50c9e5f07bdfe25c59eebc4169906b8c63af9`

102 pages when converted to PDF with LibreOffice. The title page says V4.7.5. The text is almost
the same as the untracked `SHETRAN V4.6 User Guide.docx`, the older version of the manual.

Tools checked on this machine: Typst 0.15.1, pandoc 3.11, LibreOffice 26.8, `pdftotext`, `pdftoppm`,
ImageMagick. The default Python has neither `lxml` nor `python-docx`; `xml.etree` is enough.

## Contents

| Item | Count | Notes |
|:--|:--|:--|
| Chapters / sections / subsections | 3 / 23 / 15 | Plus appendices A and B, which Word styles as sections |
| Input lines (`FR1`, `:VS05` ...) | 297 | 296 different codes; `ME1` is defined twice |
| Mentions of line codes in text and cells | about 168 | All plain text in Word |
| Word tables | 164 | Nearly all are fragments of the input-format tables |
| Captioned tables | 9 | 1.1, 1.2, 2.1–2.5, 3.1, 3.2 |
| Figures | 11 | 9 images; 2.2 and 2.3 are text boxes |
| Equations | 0 | One displayed formula in appendix B is plain text |
| Tracked changes, footnotes | 0 | |

## What goes wrong in a plain conversion

1. **Names and descriptions are separated.** In the input-format tables a cell holds a stack of
   paragraphs: names in the Format column, descriptions in the next. They match only because Word
   wraps lines at the right places. Some are already misaligned in the source (`ME2`: `TA`/`DEL`;
   `EP2`: `NM`). Pairs must be matched by meaning, not by paragraph number.
2. **Table layouts vary.** Most have six columns (Code, Format, Description, Repeat count, Data only
   required if, Notes). Sediment (2.8) has five, with a Variable Name column. Most of 2.12.1 has seven.
3. **Lines are split over rows.** From 2.9 on, the code and title are in one row and the format and
   variables in the next.
4. **Figure 2.2 disappears.** pandoc drops the text box with the example visualisation plan. Each text
   box also appears twice in the docx XML; use one copy.
5. **Figure 2.1 is damaged.** It is a WMF. Both Inkscape and LibreOffice gave unusable SVG here (empty
   page; garbled labels). It needs redrawing.
6. **Symbols use Word's Symbol font.** Nine characters: ≠ (2), α (3), ρ (4). pandoc converts ≠ and ρ
   correctly; LibreOffice's PDF text loses ρ. Check all nine by eye.
7. **Manual numbering.** Section numbers are typed into most headings; three headings are empty, and
   "3.4 Variables" is not styled as a heading at all, so it is easy to miss.
   Captions have typed numbers too.
8. **Lists of contents, tables and figures** are stored text with outdated page numbers. Typst
   generates them.
9. **Red text** marks recent additions (`BMETDATES` and its description, one `m/s`).

10. **Page orientation.** 2.2 to 2.12 are landscape (PDF pages 20–83). Everything else is portrait,
    including 2.1 and 2.13.
11. **Descriptions starting with `=`.** Many read "= .TRUE. for ..." or "= 1 gives ...". At the start of
    a Typst content block `= ` makes a heading; it must be written `\=`.

## Images

| Word file | Figure | New name |
|:--|:--|:--|
| `image1.png` | 1.1 | `rundata-file-dialog.png` |
| `image2.wmf` | 2.1 | `grid-size-specification.svg` (redrawn) |
| – (text box) | 2.2 | `visualisation-plan-example.txt` |
| – (text box) | 2.3 | `output-constants-and-variables.txt` |
| `image3.png` | 3.1 | `hdfview-catchment-map-numbering.png` |
| `image4.png` | 3.2 | `hdfview-element-numbers.png` |
| `image5.png` | 3.3 | `hdfview-number-general-properties.png` |
| `image6.png` | 3.4 | `hdfview-number-attributes.png` |
| `image7.png` | 3.5 | `hdfview-psi-time-and-attributes.png` |
| `image8.png` | 3.6 | `hdfview-psi-line-plot.png` |
| `image9.png` | 3.7 | `hdfview-theta-image-view.png` |

Confirm each against its caption when placing it.
