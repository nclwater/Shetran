#import "../../manual_common/boxes.typ": source-note, unit
#import "../../manual_common/links.typ": input-line, manual-ref

= Library of Vegetation Parameters <app-vegetation>

#source-note(<shetran-data-requirements>)[Appendix B of the report.]

See @ch-physical-properties for the meaning of the parameters and how to use them.

== Canopy and leaf parameters <sec-canopy-library>

These parameters are entered in line #input-line("ET8") of the #emph[User Guide].

#figure(
  table(columns: (1fr, auto, auto, auto, auto, auto), align: (left, ..(center,) * 5),
    table.header(
      table.cell(rowspan: 2)[Vegetation], table.cell(colspan: 2)[Canopy drainage], [Canopy storage], table.cell(colspan: 2)[Vegetation cover indices],
      ..([CK (mm/s)], [CB (#unit("mm^-1"))], [CSTCAP (mm)], [PLAI], [CLAI]).map(c => table.cell(fill: luma(215), strong(c)))),
    [Arable], [0.000014], [5.1], [1.5], [1.0], [6.0],
    [Bare ground], [0], [0], [0], [0], [1.0],
    [Grass], [0.000014], [5.1], [1.5], [1.0], [6.0],
    [Deciduous forest], [0.000014], [5.1], [5.0], [1.0], [6.0],
    [Evergreen forest], [0.000014], [5.1], [5.0], [1.0], [6.0],
    [Shrub], [0.000014], [5.1], [1.5], [1.0], [3.0],
    [Urban], [0.000014], [5.1], [0.3], [0.3], [1.0],
  ),
  caption: [Canopy and leaf parameters],
) <tab-canopy-library>

The values for the canopy storage and the vegetation cover indices are based on a review of plant parameters in temperate climates by #cite(<breuer2003>, form: "prose"). The values for CK and CB are from the SHETRAN simulation of the Tyne catchment @dunn1995.

The values for CLAI are the maximum during the year. Some of them, particularly for arable and deciduous land, vary through the year, and values that vary with time should be used.

== Root density function <sec-root-library>

@tab-root-library suggests root density functions (RDF) for standard vegetation types. They depend on the depth below the ground. In SHETRAN the function is entered as the proportion of roots in each cell (line #input-line("ET18") of the #emph[User Guide]).
The rooting depth must not be larger than the soil depth.

#let depths = ("0.1", "0.2", "0.3", "0.4", "0.5", "0.6", "0.7", "0.8", "0.9", "1.0", "1.2", "1.4", "1.6", "1.8", "2.0")
#let vegetation = (
  ([Arable], "0.8", ("0.31", "0.228", "0.17", "0.1", "0.072", "0.06", "0.04", "0.02")),
  ([Bare \ ground], "0.1", ("1.0",)),
  ([Grass], "1.0", ("0.25", "0.18", "0.15", "0.12", "0.1", "0.08", "0.06", "0.03", "0.02", "0.01")),
  ([Deciduous \ forest], "1.6", ("0.178", "0.144", "0.126", "0.108", "0.094", "0.08", "0.066", "0.052", "0.04", "0.027", "0.04", "0.027", "0.018")),
  ([Evergreen \ forest], "2.0", ("0.13", "0.12", "0.11", "0.1", "0.09", "0.08", "0.07", "0.06", "0.05", "0.03", "0.06", "0.04", "0.03", "0.02", "0.01")),
  ([Shrub], "1.0", ("0.25", "0.18", "0.15", "0.12", "0.1", "0.08", "0.06", "0.03", "0.02", "0.01")),
  ([Urban], "0.5", ("0.4", "0.3", "0.2", "0.07", "0.03")),
)
#for (name, depth, values) in vegetation {  // the proportions of each type must add up to 1
  assert(calc.abs(values.map(float).sum() - 1) < 1e-9, message: "Root density function does not add up to 1")
}

#figure(
  table(columns: vegetation.len() + 1, align: center,
    table.header([Depth of cell \ below ground (m)], ..vegetation.map(v => v.at(0))),
    ..for (i, depth) in depths.enumerate() {
      ([#depth], ..vegetation.map(v => [#v.at(2).at(i, default: "")]))
    },
    [*Total rooting \ depth (m)*], ..vegetation.map(v => [*#v.at(1)*]),
  ),
  caption: [Root density functions: proportion of roots in each cell],
) <tab-root-library>

== Evapotranspiration parameters <sec-et-library>

If potential evaporation ($E_"rc"$) is used (see @sec-ratio-literature), a function for the ratio of actual to potential evapotranspiration ($E_"a" \/ E_"rc"$) is necessary. @tab-et-library contains it for standard vegetation types. It is entered in line #input-line("ET16") of the #emph[User Guide].

#figure(
  table(columns: 4, align: center,
    table.header([Soil moisture \ tension (m)], [Forest], [Arable and \ grassland], [Shrub, urban \ and bare soil]),
    [−1000], [0], [0], [0],
    [−150], [0.05], [0.03], [0.02],
    [−50], [0.2], [0.12], [0.08],
    [−20], [0.5], [0.3], [0.2],
    [−10], [0.8], [0.48], [0.32],
    [−1], [1.0], [0.6], [0.4],
    [−0.1], [1.0], [0.6], [0.4],
  ),
  caption: [Ratio of actual to potential evapotranspiration ($E_"a" \/ E_"rc"$)],
) <tab-et-library>

*Forests.* The maximum ratio given here for forest is 1.0, although it is often similar to that of grassland. The total evapotranspiration of forests is higher because more intercepted water evaporates from the canopy, as a result of the lower aerodynamic resistance.
With this method SHETRAN does not simulate the very high evaporation of intercepted water, because its maximum rate is the potential evaporation. A high value for the crop coefficient and a high canopy storage capacity are often used to compensate for this, see #manual-ref("theory", "sec-tall-vegetation").
