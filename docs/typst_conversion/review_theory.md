# Review of the theory manual against its sources

Independent review of `docs/manual_theory` (commit 0d72f2e). The other files in this directory were not read before or during the review.

Result: 0 errors, 9 minor findings, 19 remarks, and 11 short passages that are nearly copied. No wrong sign, exponent, subscript or number was found in an equation or in a table of values.

## What was checked and how

| Chapter | Source | Method |
|---|---|---|
| 1 to 7 | SHETRAN Water Flow Component, Equations and Algorithms (2008) | text line by line; equations, tables and figures as images |
| 3.5 | SHETRAN Version 4: Data Requirements, Appendix C | extracted text of all four pages; two of them (C2, C3) also as images |
| 8 | Lukey et al. (1995), scan of 54 pages | page images and recognised text (OCR) |
| 9 | Ewen (1995), scan of 27 pages | page images and recognised text |
| 10 | Birkinshaw & Ewen (2000a), 17 pages; 10.4: `docs/formula_docs/Plant uptake of nitrogen (subroutine mnplant).md` | extracted text; equations, tables and figures as images |
| 11 | SHETRAN-Reservoir Technical Guide V1 (2020) | converted text and the images of the document |
| Bibliography | reference lists of the sources | entry by entry, in the built PDF |

The Typst side was read as source text and in the built PDF (`shetran_theory_manual.pdf`, 85 pages, printed page = PDF page - 6).

Severity: **error** = a user would calculate or understand something wrongly; **minor** = a statement is lost, changed or unclear; **remark** = a silent correction, a small omission or a matter of layout.

All findings and line numbers refer to commit 0d72f2e and to the PDF supplied for the review. While this report was being written, `manual_common/references.bib` was changed in the working tree by somebody else. That change already covers T26 and T28; it was not reviewed, and later line numbers in that file have moved by about 8.

Paths are relative to `docs/manual_theory/`, unless they start with `manual_common/`. "p." is the printed page of the source; "PDF p." the page of the file.

## Findings

### Chapters 1 and 2

No findings.

### Chapter 3

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T1 | minor | Data Requirements p. 51, Eq. C1 | `chapters/03-evapotranspiration.typ`:199, 213 | Source: "E = potential evapotranspiration for a particular crop (kg/m2/s ≡ mm/s)". Typst says that C1 is the same as Eq. 3.5, where the left side is E_a, "actual evapotranspiration". The list of units gives only the unit of E. The meaning of E in the appendix is lost, and line 226 then speaks of "the potential evapotranspiration" without a link to it. Suggestion: add the meaning at line 213. |
| T2 | remark | Water flow report PDF p. 47, Fig. 3.4 | `figures/evapotranspiration.typ`:97, 102 | Source: "Calculation of E_aE_t for each node" and "Soil UZ column". Typst: "Calculation of E_a for each node" and "Soil column". Probably a sensible correction, but not mentioned. |
| T3 | remark | Data Requirements p. 52 | `chapters/03-evapotranspiration.typ`:212-221 | The unit of the wind speed u (m/s, measured 2 m above the vegetation) is missing in the list of units. |
| T4 | remark | Data Requirements p. 53 | `chapters/03-evapotranspiration.typ`:234 | "50 s/m for grass to 5 s/m for forests": the source gives the numbers without a unit. The unit is right, but added. |
| T5 | remark | Data Requirements p. 53 | `chapters/03-evapotranspiration.typ`:255 | The source cites Shuttleworth (1993) "p4.15" for the potential evaporation and "p4.150" for the reference crop. Typst gives p. 4.15 for both. The second number is probably a typing error in the source; the change is not mentioned. |

### Chapter 4

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T6 | remark | PDF p. 17 | `chapters/04-overland-channel.typ`:88 | Source: "(Fig. 4.3 (a), (d) and (e))" for inflow to the channel. Typst: only "(a)". The published figure has only three parts, so (d) and (e) do not exist. The change is not mentioned. |
| T7 | remark | PDF p. 48, Fig. 4.1 | `figures/overland-channel.typ`:36, 37 | Layout: the indices of the labels Q_LNK and Q_BNK lie on the lines of the bank and are hard to read. |

### Chapter 5

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T8 | remark | PDF p. 29, Eq. 5.18 | `chapters/05-subsurface.typ`:237 | Source: n.(k_r K.Δh) = q_l, with Δ. Typst: ∇h. This is certainly meant, but it is a silent correction. (Eq. 5.7 at line 159 keeps Δh, as in the source.) |

Eq. 5.13 is missing in the published report. The manual says so and gives the formula of the program. This formula was not compared with the code.

### Chapters 6 and 7

No findings. Chapter 6 has two harmless additions: the variable MSM (`chapters/06-snowmelt.typ`:80) and the meaning of L_wi directly after Eq. 6.7 (:147). The wrong reference "Eq. 7.13" of the source is correctly 6.13.

### Chapter 8

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T9 | remark | pp. 37-42, list of symbols | `chapters/08-sediment.typ`:735, 736, 743, 749, 772, 788 | Six units differ from the source, without a note: c_i (m m⁻¹) → m³ m⁻³; c_df (m m⁻¹) → "-"; d'_c,i (-) → m; D_gra (m) → "-"; G_eff,i (-) → m³ s⁻¹; m_i (m) → "-". All six are sensible corrections. |
| T10 | remark | p. 42 | `chapters/08-sediment.typ`:797 | Q: source "overland flow water discharge"; Typst "discharge". Sensible, since Q is also used for the channel. |
| T11 | remark | p. 40 | `chapters/08-sediment.typ`:548, 764 | The symbol FBETA_i of the source is written FBETA_f, as in Eq. 42. Not mentioned. |
| T12 | remark | p. 9 | `chapters/08-sediment.typ`:215-219 | The citation "(Parkin, 1995)" for PLAI and CLAI is replaced by a reference to section 3.3. |

### Chapter 9

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T13 | minor | p. 421 | `chapters/09-contaminants.typ`:62 | "showed that a diffusion equation describes the dispersion in a tube well" can be read as "in a tube well" (a kind of borehole). The source means that dispersion through a tube can be modelled accurately with a diffusion equation. Suggestion: "describes well the dispersion in a tube". |
| T14 | remark | p. 439 | `manual_common/references.bib`:344 | Purnama & Bathurst (1991), "Basis for the ground surface ...": the contaminant paper gives report number NSS/R233, the sediment report NSS/R232 (it has R233 for another report). The manual uses R232 for both chapters. Probably right; not mentioned. |
| T15 | remark | pp. 417-420, 436-440 | `chapters/09-contaminants.typ` | Left out: the aim of SHETRAN and the flow and sediment processes of the version of that time; up to 100 cells per column, computing time and memory; FORTRAN 77 and quality assurance; the planned heat component; Figs 16.1 to 16.6 with the two dilution regimes; the statement that the result of a test also depends on the skill of the modeller; the criticism of calibration; the test on the Rimbaud catchment; the discussion (section 16.8), including the statement that the upwind approximation is the only significant compromise. Most of this is history. The last statement and the one about the modeller may be worth a sentence. |
| T16 | remark | p. 439 | `chapters/09-contaminants.typ`:347, `manual_common/references.bib`:496 | Demidovich & Maron (1987): the page "484ff" of the source is not kept. |

### Chapter 10

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T17 | minor | p. 13 | `chapters/10-nitrate.typ`:363 | Source: "The potential **rate** for plant uptake of nitrogen was calculated as 20/(1 + 19 e^(-0.12t)) g N m⁻³ **day⁻¹**". Typst: the **sum** since 3 June, in g m⁻³. The change is right: the slope of this function is 0.11 at the start and has its maximum of 0.6 on 28 June, as both texts say. But the manual silently differs from the source. Suggestion: add that the paper calls it a rate. |
| T18 | minor | p. 8 | `chapters/10-nitrate.typ`:204 | Source: in saturated regions the denitrification rate "**may be** limited by the supply of organic matter" (Korom, 1992). Typst: "Below the root zone this is **often not true**". This is stronger than the source. |
| T19 | minor | p. 4, Fig. 3 (lower part) | `figures/nitrate.typ`:102-121 | In the source an arrow leaves N litter and splits: one branch goes to N humus, the other returns to N litter. The redrawn figure has only the arrow to N humus. (The same loop is drawn for C litter.) |
| T20 | minor | p. 14 | `chapters/10-nitrate.typ`:326 | The source says that the differences are "**likely** to be associated with" the simple set-up, and gives the cause: 1980 was a fallow year, so there was much nitrate in the deeper soil at the start of 1981. Typst states the first as a fact and leaves out the second. |
| T21 | minor | `mnplant.md`, "Hardcoded Data" | `chapters/10-nitrate.typ`:293 and Table 10.1 | The source says that the values of N are fixed in the program ("Hardcoded Data"). This is not said in the manual, so a reader may look for an input line. |
| T22 | remark | p. 14 | `chapters/10-nitrate.typ`:328 | Source: the nitrate concentration "is quite sensitive to" k_h and k_p,NO3. Typst: "depended most on". Fig. 9 of the paper supports this, but the text does not say it. |
| T23 | remark | p. 6, Table 1 | `chapters/10-nitrate.typ`:392 | Unit of time: source "day⁻¹", Typst "day". Silent correction. |
| T24 | remark | p. 7, Eq. 14 | `chapters/10-nitrate.typ`:155 | "log to the base 10" is added; the source does not give the base. It is right (the curve is continuous at -0.6 m only with base 10). |

### Chapter 11

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T25 | remark | "Code testing", Figs 4 and 5 | `chapters/11-reservoir.typ`:55 | "the water level rose until the outflow was in balance" is not in the text of the guide; it is read from Fig. 4. In this figure the active column goes 2, 4, 5, so "the columns changed one after the other" is not quite exact (column 3 is not used). |

### Bibliography

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| T26 | minor | reference lists | `manual_common/references.bib`:94, 627, 650, 702, 722 | The word "and" in the publisher is printed as a comma: "John Wiley, Sons" (Herschy), "Longman Scientific, Technical" (Harris, Jenkinson, Wild), "Institute for Land, Water Management" (Vanclooster et al., 1994). Remedy: a second pair of braces, as already done at line 12, or `\&` as at line 408. Lines 821, 904, 977, 995, 1088 and 1172 have the same form; they are not cited in this manual, but probably in the others (not checked). |
| T27 | minor | Water flow report PDF pp. 38-39; Data Requirements, section 10 | `manual_common/references.bib`:11-13, 741-743 | Two different reports are both printed as "Newcastle University (2008)", without a and b. The titles are given in full in the source boxes, so there is no confusion in the text now. |
| T28 | remark | Data Requirements, section 10 | `manual_common/references.bib`:160 | Rutter et al. (1975): printed "p. 367", as in the water flow report. The Data Requirements give the full range 367-380. |

Further differences in the bibliography, all correct and not counted as findings: Vanclooster et al. (1995) has the author Feyen instead of Christiaens; Shaffer et al. (1983) has Molina J.A.E., Larson and Lauenroth (source: Molina A.E., Larsen, Lavenroth); Wagenet & Hutson (1989) has Hutson J.L. (source: J.A.); Anderson (1968) has volume 4(1) (source: "431"). Birkinshaw & Ewen 2000b is printed before 2000a.

## Copied sentences in chapters 8, 9 and 10

The recognised text of the sources was compared with the text of the built PDF in two ways: runs of 8 or more equal words, and sentences of 10 or more words of which at least 42 % of the word triples occur close together in the source.

No complete sentence of the running text is copied. Apart from titles, citations, equations and lists of names, these passages are the same or nearly so. Most are entries in tables of symbols, where there is little choice of words:

| No. | Source page | Typst file:line | Common words |
|---|---|---|---|
| C1 | sediment p. 23 | `chapters/08-sediment.typ`:758 | "rate of deposition of fine sediment per unit length of channel" (11 words, identical) |
| C2 | sediment p. 34 | `chapters/08-sediment.typ`:674 | "cross-sectional area, width, depth, discharge, slope and velocity" (list) |
| C3 | sediment p. 35 | `chapters/08-sediment.typ`:686 | "Silt, clay and fine sand (D < 0.25 mm) can form one group" (source: "one size fraction"); the next sentence is similar |
| C4 | sediment p. 36 | `chapters/08-sediment.typ`:714 | "typically the height of the base of the [vegetation] canopy above [the] ground [level]" |
| C5 | sediment p. 39 | `chapters/08-sediment.typ`:754 | "depth of loose sediment on the hillslope, or of bed sediment" |
| C6 | sediment p. 25 | `chapters/08-sediment.typ`:552 | "... the rate at which fine sediment settles ..., and this in turn is limited by the fine sediment available from inflow and erosion"; **the only longer sentence close to the source** |
| C7 | sediment p. 17 | `chapters/08-sediment.typ`:373 | "the detached material ... has the size distribution of the bank material" (source: "retains") |
| C8 | contaminant p. 440 | `chapters/09-contaminants.typ`:429 | "contaminant at the ground surface or the bottom of a column" |
| C9 | contaminant p. 418 | `chapters/09-contaminants.typ`:394 | "between the river water and the bed surface layer" |
| C10 | contaminant p. 430 | `chapters/09-contaminants.typ`:314 | "bk for river bank, D for sediment dispersion, sb for river bed, and sd for newly deposited sediment" |
| C11 | contaminant p. 431 | `chapters/09-contaminants.typ`:343 | "the water, the bed surface layer and the bed deep layer" |

Chapter 10: nothing except "lateral flow ... into a face of a column" and "per unit depth" in Table 10.3 (source p. 6).

A word comparison does not find sentences that keep the structure of the source but use other words. While reading, no such case was noticed.

## Number of equations and table values compared

| Chapter | Numbered equations | Tables |
|---|---|---|
| 1, 2 | none | none (Fig. 2.4 is a table in the manual: all entries) |
| 3 | 6 of 6, and 4 lines without a number | none |
| 3.5 | 5 of 5 (C1 to C5) and f(u) | all numbers in the text |
| 4 | 19 of 19 | none |
| 5 | 17 of 18 (5.13 is not in the source) | 5.1: 14 rows; 5.2: 12 rows and the footnotes |
| 6 | 17 of 17 | none |
| 7 | none | none |
| 8 | 49 of 49 | 8.1 to 8.5: 46 values; 8.6 and 8.7: all entries |
| 9 | 30 of 30 | 9.1: 12 parameters; 9.2: all symbols |
| 10 | 30 of 30, and the 2 of section 10.4 | 10.1: 4 values; 10.2: 19 parameters, 38 values; 10.3: all symbols |
| 11 | 1 of 1 (Qd = f(Zu) in Fig. 3 of the guide) | none |

## What was not checked

- Whether the sources or the manual agree with the program code. This includes Eq. 5.13 and the contents of the orange boxes.
- The input lines (CM.., MN.., SY.. and so on) and section numbers of the other manuals that are named in the text and in Tables 9.1 and 10.2.
- The original publications behind the bibliography. The entries were only compared with the reference lists of the sources. The entries for Hughes (2020, 2021) are not in any of these lists.
- Pages 51 and 54 of the Data Requirements were compared as text only, not as images.
- The scale of redrawn figures. Contents, labels and arrows were compared, not lengths or the exact course of curves.
- The recognised text of the scans contains reading errors, so single short copied runs in chapters 8 and 9 may have been missed.
- Whether the PDF was built from exactly this commit: its title page says "22aa574-dirty". The equations and tables were read in the PDF, the line numbers come from the files of 0d72f2e.
- Entries of `references.bib` that this manual does not cite.
