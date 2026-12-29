# Independent review of the Setup Guide

State reviewed: commit `0d72f2e`, PDF `/tmp/shet/review/pdf/shetran_setup_guide.pdf` (75 pages).
The other files in `docs/typst_conversion/` were not read.

## What was checked and how

- The text of all sources was read next to the Typst text of all chapters (1 to 10) and appendices A and B, statement by statement.
- All values of the tables were compared one by one: overview tables, soil library, vegetation library, root density, evapotranspiration ratios, ranges of the GUI, mass balance of the worked example.
- Input line codes: compared by eye in each section. In addition the codes in the Data Requirements report and in the built PDF were counted with a script. No code is missing.
- Page numbers in citations were compared one by one, and the entries of the bibliography with section 10 of the report.
- Equations and exponents were checked on rendered pages (saturated conductivity, specific storativity, Rutter parameters, polynomial for the overland flow, ratio of actual to potential evapotranspiration).
- Figures: all 24 figures and the 3 icons of chapter 10 were compared with the pages of the worked example. All are the right ones at the right place. The two reservoir figures are identical to the images of the source. The soil triangle was compared with page 47 of the report.
- Listings were compared with the source and with `examples/` (Aire at Kildwick Bridge, Cobres, dunsop-hot1/2, reservoir-*).
- Table of all tags (table 5.4): compared with the comments in both library files. No tag is missing.

Severity: *error* = wrong content; *minor* = small loss or change, or a visible defect; *remark* = for information or a matter of taste.
"DR" is the Data Requirements report; its page numbers are the printed ones.

## Findings

### Chapter 1

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S1 | minor | Standard Version p. 1 | `chapters/01-ways.typ:9` | Source: "there are various things (such as boundary conditions) that can only be done in the standard version". Typst: "some features, such as **most** boundary conditions, are only available in this way". The restriction "most" is new and not marked. It fits the tag `BaseFlowBoundary` of the present SHETRAN-Prepare, so it may be intended. |
| S2 | remark | - | `chapters/01-ways.typ:77` (columns: line 54) | Layout: in table 1.2 (PDF page 11) the word "Evapotranspiration" is wider than its column and runs over the cell border. |
| S3 | remark | - | `chapters/01-ways.typ:38` | Layout: in table 1.1 the group title "Distributions" is the last line of printed page 1, and its rows start on the next page. |
| S4 | remark | DR p. ii | `chapters/01-ways.typ:14-16` | The report says about itself: "Note, this report needs some work on it". The Typst text does not mention that the source calls itself unfinished. |

### Chapter 2

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S5 | remark | DR p. 11 | `chapters/02-spatial-data.typ:45` | The web address of the USGS data (`http://edcwww.cr.usgs.gov/landdaac/gtopo30/gtopo30.html`) is left out. The name GTOPO30 is kept. |

### Chapter 3

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S6 | **error** | DR p. 25 and 41 | `chapters/03-physical-properties.typ:255`; `../manual_common/references.bib:67-73` | Wrong reference. Source: "Feddes, R.A., Kowalik, P., Kolinska-Malinka, K. and Zarandy, H (1976). Simulation of field water uptake by plants using a soil water dependent root extraction function. Journal of Hydrology, 31, 13-26." The key `feddes1976` is another paper: "Feddes, Kowalik, Neuman & Bresler (1976) Finite difference and finite element simulation of field water uptake by plants, Hydrological Sciences Bulletin, 21, 81-98". The Theory Manual uses the same key (`manual_theory/chapters/03-evapotranspiration.typ:108` and `:117`), so a second entry with its own key is needed. |
| S7 | minor | DR p. 19 | `chapters/03-physical-properties.typ:68` | Added statement. Source: "the rate of discharge per unit area through a saturated medium". Typst: "the discharge per unit area through a saturated medium **at a unit hydraulic gradient**". The addition is physically right but not in the source and not marked. |
| S8 | remark | DR p. 21, 22, 23, 44 | `chapters/03-physical-properties.typ:119, 164, 167, 200`; `../manual_common/references.bib:148-154` | The source cites "Rutter et al. (1972)", the Typst text "Rutter et al. (1971)". It is the same paper (Agricultural Meteorology, 9, 367-384), so only the year differs. |

### Chapter 4

No errors found.

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S9 | remark | DR p. 29 | `chapters/04-time-data.typ:47` | Source: "generalized Newman-Scott rainfall model". Typst: "generalised Neyman-Scott rainfall model". Silent correction of a spelling mistake; it looks right. |

### Chapter 5

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S10 | minor | Sediments and Snow p. 4 and 5 | `chapters/05-prepare.typ:171-183` | Detail lost. In the visualisation plan `s_t_dp` appears twice, once for the grid squares (number 14, `SCOPE^squares`) and once for the rivers (number 15, `SCOPE^rivers`); `s_dis` is for rivers and `s_v_er` for squares. The source also says that the additional output is "in types 6-15". Typst only says "three additional variables" and does not say for which elements. |
| S11 | remark | Easy Setup p. 3 | `chapters/05-prepare.typ:88` | Source: "Four soil category types are defined". Typst gives the number of vegetation types (7) but not of soil categories. The present library file has 5 categories. |
| S12 | remark | Easy Setup p. 3 | `chapters/05-prepare.typ:105` | Source: "Saturated water content (porosity)". The explanation "(porosity)" is lost. |

### Chapter 6

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S13 | remark | Standard Version p. 4 | `chapters/06-standard-files.typ:84` | Source: "When completed **successfully** the window will disappear". Typst: "At the end the window disappears". |
| S14 | remark | Standard Version p. 4 | `chapters/06-standard-files.typ:87` | For the start in the command prompt the step "Select the rundata file" is lost. |

### Chapter 7

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S15 | minor | Initial conditions p. 1 | `chapters/07-initial-conditions.typ:61-68` | Typst: "The example Cobres contains these lines in `input_cob_vsd.txt`", with `3 55 0 1` below VS03. This matches the source, but the present file `examples/Cobres/model/input_cob_vsd.txt` has `3 35 0 1`. As the sentence names the present example, use 35 or say that the listing is from the guide. The heads in lines 100-107 are also those of the guide (they start with 5.798; the present `output_should/output_cob_vsi.txt` starts with 5.498). |
| S16 | remark | `Hotstart.md`, code comments | `chapters/07-initial-conditions.typ:141, 146, 147` | The source marks three meanings as uncertain with a question mark: QSA "overland flow?", SMELT "water in meltwater slug?", TMELT "temperature of eltwater slug?". Typst gives them as facts. |

### Chapter 8

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S17 | remark | Reservoir guide, section 5 | `chapters/08-reservoirs.typ:154` | Source text: "at element **241** (in Crummock)". Typst: "element **247** in Crummock". The listing in the source (figure 8) and the example file have 247, so the change looks right, but it is not marked. |
| S18 | remark | Reservoir guide, sections 2 and 3, "Step 2" | `chapters/08-reservoirs.typ:74, 84` | The source names the modules FR37, OC35, FR35, and in "Step 2" also OC37. Typst names the data lines FR39 (title FR37), OC36 (title OC35), FR35b and FR35d. OC37 is not mentioned. |
| S19 | remark | Reservoir guide, "Purpose", sections 1 to 3, "Step 2" | `chapters/08-reservoirs.typ:72-92` | Left out: the statements that an improved procedure is planned (automatic replacement of the elevations; a SHETRAN-Reservoir-Prepare that removes links with a lake mask), and that guidance can be given for the change by hand. |

### Chapter 9

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S20 | remark | Good simulation p. 2 | `chapters/09-calibration.typ:87` | Source: "soil moistures, water table depths and **soil moistures** (theta, ph_depth and srf_dep ...)". Typst: "soil moistures, water table depths and **depths of surface water**". Silent correction that fits `srf_dep`. |

### Chapter 10

All text, values and figures agree with the three sources.

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S21 | remark | - | `chapters/10-gui.typ:251` | Layout: in table 10.3 (PDF page 62) the headers "Precipitation", "Transpiration" and "evaporation" fill their columns completely and touch the lines. |
| S22 | remark | - | `chapters/10-gui.typ:288, 305`; also `chapters/08-reservoirs.typ:139` | Layout: the long file name does not fit on the line, so the line before it is stretched with very wide gaps (PDF pages 64, 65 and 47). |

### Appendix A

All 60 values of the soil table agree.

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S23 | remark | DR p. 47 | `figures/soil-triangle.typ:51` | The point for loamy sand is at 85 % sand and 6 % clay, as in the table. In the figure of the source it is further right, at about 80 % sand (measured in the image, so approximate). The label "Loamy sand" now lies across the line between sand and loamy sand. All other points and class limits agree. |

### Appendix B

All values agree. The only difference is a correction: in the root density of urban areas the source has "03" at 0.2 m (p. 49), Typst has 0.3 (`chapters/b-vegetation.typ:47`). This is right, as the column then adds up to 1.

### Bibliography

| No. | Severity | Source page | Typst file:line | Finding |
|:--|:--|:--|:--|:--|
| S24 | minor | DR p. 43 | `../manual_common/references.bib:1010` | The title of Palmer et al. (1964) is printed with the LaTeX command: "Transpiration response of \emph{Atriplex nummularia} Lindl. ..." (PDF page 74). |
| S25 | minor | DR p. 41 to 45 | `../manual_common/references.bib:821, 904, 977, 995, 1088, 1172` | Publishers with "and" are printed as a list with a comma: "John Wiley, Sons" (Calder 1990, Martinec 1975, Morris 1985), "Longman Scientific, Technical" (Gregory 1988), "Chapman, Hall" (Shaw 1994), "Angus, Robertson" (Wiesner 1970). Double braces around the name would probably prevent this, as in line 742. |
| S26 | minor | DR p. 44 | `../manual_common/references.bib:160` | Rutter, Morton & Robins (1975): source "12, 367-**380**", Typst "12, p. 367". The last page is missing. |
| S27 | minor | - | `../manual_common/references.bib:1220-1298`; `chapters/05-prepare.typ:8` | The guides of Newcastle University have the same author and year (four of 2016, two of 2012, two of 2013 in this manual) and are printed without a, b, c. "The guide of Newcastle University (2016)" in the source box of chapter 5 is therefore not clear: the same box gives the full reference of another guide of 2016. |
| S28 | remark | DR p. 43 | `../manual_common/references.bib:1002` | Mualem (1978): source "generalized **microscopic** approach", Typst "generalized **macroscopic** approach". Silent correction; as far as I know the title of the paper has "macroscopic". Not checked against the paper. |

## What was not checked

- Whether the sources or the Typst text agree with the program code (not part of the task).
- Appendix C of the Data Requirements report, which went to the Theory Manual.
- The targets of the references to the other manuals: only that a section or line number is printed, not that the section contains what is promised.
- The bibliography against the original papers. It was only compared with the reference list of the report.
- Whether the web links and videos still work.
- The Technical Guide for reservoirs in the zip file, and the Word file of the reservoir User Guide itself. The extracted text and images were used.
- `summary.typ`, the lists of contents and the shared style files, except where they affect the points above.
- The report's own references that are not cited in these chapters (Shuttleworth 1979, Thom & Oliver 1977).
