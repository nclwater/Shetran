# Answers to the reviews of the conversion (step 4)

Each manual was reviewed by an agent that had not written it. The reports `review_user.md`, `review_setup.md`,
`review_theory.md` and `review_developer.md` are unchanged; their line numbers refer to commit `0d72f2e`.

| Manual | Errors | Minor | Remarks |
|:--|:--|:--|:--|
| User | 1 | 4 | 9 |
| Setup | 1 | 8 | 19 |
| Theory | 0 | 9 | 19 |
| Developer | 6 | 12 | 7 |

## User Guide

| No. | Answer |
|:--|:--|
| U1 | Corrected: metres above the ground or the channel bed. The code (`OCABC`) and the Setup Guide agree. |
| U2 | Corrected: listings and mass balance are now those of the present example. |
| U3 | Corrected: present name of the log file, and that it cannot be chosen. |
| U4, U8, U10, U11, U13, U14 | Corrected. |
| U5 | Corrected: note that version 4.4.5 ignored PMAX and PALFA. |
| U6 | Not changed: the present program writes the HDF5 file on Linux too. |
| U7 | Not changed: the steps are described in the text. The pictures show an old version of HDFView. |
| U9 | Not changed: the list is complete, the number is not needed. |
| U12 | Corrected: an example, and a reference to the Setup Guide. |

## Setup Guide

| No. | Answer |
|:--|:--|
| S1 | Not changed: "most" is intended, as SHETRAN-Prepare now has the tag `BaseFlowBoundary`. |
| S2, S21, S22, S23 | Corrected (widths, table 10.3 turned round, line breaks, position of the name). |
| S3 | Step 5, when the page breaks are final. |
| S4 | Corrected: the source box says that the report calls itself unfinished. |
| S5 | Not changed: address of a server of that time (not tested); the name GTOPO30 is enough to find the data. |
| S6 | Corrected: own entry `feddes1976extraction`. |
| S7 | Not changed: without the gradient the definition would be incomplete. |
| S8 | Not changed: the paper is from 1971 (Agricultural Meteorology, 9). |
| S9, S17, S20, S28, and "Zaradny" for "Zarandy" in S6 | Not changed: intended corrections of slips in the sources; now recorded here. |
| S10 to S14 | Corrected. |
| S15 | Corrected: all three listings are now those of the present example. |
| S16 | Corrected with the code: flow through each face, water in the slugs (mm), and the *time* when a slug reaches the bottom of the snowpack (not its temperature). |
| S18 | Corrected: OC37 added. |
| S19 | Not changed: plans of 2020, not a description of the present procedure. |
| S24, S25, S26 | Corrected. |
| S27 | Typst does not print a, b, c for this style. The text now names the title where a guide is cited. |

## Theory Manual

| No. | Answer |
|:--|:--|
| T1, T3 | Corrected. |
| T2, T4 to T6, T8 to T12, T14, T23, T24 | Not changed: sensible corrections or additions; now recorded here. |
| T7, T13, T19 | Corrected. |
| T15 | Not changed: history of the version of that time. The limits of the numerical method are in the chapter. |
| T16 | Not changed: the entry is the whole book. |
| T17, T18, T20, T21, T22 | Corrected. |
| T25 | Corrected: "the active column changed with the level". |
| T26, T28 | Corrected. |
| T27 | As S27; the source boxes give the full titles. |
| C1 to C5, C7 to C11 | Not changed: definitions of symbols and lists of terms. |
| C6 | Written anew. |

## Developer Guide

| No. | Answer |
|:--|:--|
| D1, D2, D3, D4 | Corrected: order as in the file, and the opposite order in Fortran; code `M` for all lists. |
| D5 | Warning box and unit in table 4.7. Entry in `code_check.md` in step 6. |
| D6, D7 | Corrected in the manual. The missing comments in the code go to the list for the user (step 6). |
| D8 | The differences in the FORD comments (`DELONE`, `PLAI`) go to the list for the user (step 6). |
| D9 to D15, D17 to D21 | Corrected. |
| D16 | Corrected: a paragraph explains the notation of units and titles. |
| D22 | Added. |
| D23 | Corrected: wider column. |
| D24 | Step 8. |
| D25 | List for the user (step 6). |

## Second look

The same reviewers looked at all corrections, with the changed tables, listings and figures. What they still found was
corrected as well:

| Manual | Point |
|:--|:--|
| User | Table 2.2: the longer unit squeezed the other columns; widths are now fixed. Name of the example and wording of the water balance in chapter 3. |
| Setup | Table 7.1: QOC is positive to the east and north (`OCmod.f90:2375-2378`), only QSA into the element. The name "Loamy sand" is now outside the triangle. |
| Theory | Chapter 10: "in saturated ground"; the sentence on sensitivity was too close to the paper. Unit of u with its equation. |
| Developer | The examples name the nitrate files, but do not contain the output; meaning of −1 in the HDF5 file. |

## Review of the finished manuals (step 7, `review_final.md`)

34 findings, 9 of them errors. Each was looked up in the source code or in the manual before it was corrected.

| Finding | Answer |
|:--|:--|
| F1 to F9 (errors) | all confirmed and corrected |
| F10 | corrected in the box of theory 7; short notes in theory 1 and 3 |
| F11 | added to the box and to the list of possible code errors, marked as not tested by a run |
| F12 | sentence below equation 10.26 and in table 10.2 |
| F13, F14, F16 | corrected |
| F15 | sign of equation 10.12 corrected; named in the source box, as is the missing θ of 10.30 |
| F17, F18 | "Read in but has no effect in the current version" |
| F19 to F24, F26, F29 | corrected |
| F25 | text says that the report gives no unit and that it is probably inches |
| F27 | solved: "2\*DBI" means 2\*DBS, found in the code (`FRmod.f90:4682, 4770`, `CMmod.f90:2039-2042`) and confirmed with runs of the Slapton example. CM17 corrected, error added to the list in `code_check.md` |
| F28 | remark in the text before the figure |
| F30 | both sentences deleted |
| F31 | short names on the title pages of the setup and theory manuals |
| F32, F34 | space after the note; lists of up to 10 symbols stay on one page; "(Equation 3.4)" moved |
| F33 | places corrected in `code_check.md` |
| Second look: S1 to S8 | confirmed in the source code and corrected; S1 (water from springs is lost) with warning boxes in theory 5.4.7 and setup 4.3.2. S8 and S9 are in the list of possible code errors, S9 as uncertain |
| Weir coefficients in setup 4.2 (6, 10 and 50) | same values in the report (5.3); kept, unusual jump mentioned to the user |
