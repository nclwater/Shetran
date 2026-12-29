#import "../../manual_common/boxes.typ": source-note
#import "../../manual_common/links.typ": input-line, manual-ref
#import "../figures/soil-triangle.typ": soil-triangle

= Library of Soil Parameters <app-soil>

#source-note(<shetran-data-requirements>)[Appendix A of the report.]

@tab-soil-library contains typical parameters for the soil types. They are entered in line #input-line("VS05") of the #emph[User Guide]. See @ch-physical-properties for how to use them.

#figure(
  table(columns: (1fr, 1.3cm, 1.3cm, 2.1cm, 2.1cm, 2.3cm, 2.1cm, 2.1cm), align: (left, ..(center,) * 7),
    table.header([Soil type #super[1]], [Sand \ (%)], [Clay \ (%)], [Saturated water content #super[2]], [Residual water content #super[3]], [Saturated conductivity (m/day) #super[4]], [van Genuchten $alpha$ (1/cm) #super[3]], [van Genuchten $n$ #super[3]]),
    [Clay], [20], [60], [0.544], [0.326], [0.014], [0.00458], [1.443],
    [Silty clay], [10], [40], [0.529], [0.212], [0.019], [0.00654], [1.531],
    [Silty clay loam], [10], [27], [0.507], [0.144], [0.036], [0.00724], [1.608],
    [Silt loam], [10], [10], [0.452], [0.093], [0.163], [0.00515], [1.681],
    [Clay loam], [35], [27], [0.489], [0.153], [0.055], [0.00923], [1.657],
    [Sandy silt loam], [35], [10], [0.434], [0.086], [0.317], [0.00838], [1.587],
    [Sandy clay], [52], [40], [0.499], [0.233], [0.029], [0.01069], [1.879],
    [Sandy clay loam], [65], [24], [0.461], [0.167], [0.103], [0.01236], [2.071],
    [Sandy loam], [65], [10], [0.412], [0.098], [0.622], [0.01441], [1.736],
    [Loamy sand], [85], [6], [0.370], [0.075], [1.467], [0.01986], [1.793],
    [Sand], [92], [5], [0.352], [0.066], [5.040], [0.02296], [1.847],
    [Peat #super[5]], [-], [-], [0.910], [0.319], [0.464], [0.012], [1.536],
  ),
  caption: [Library of soil parameters],
) <tab-soil-library>

Notes:

+ The values are calculated for the centres of the British textural classes, see @fig-soil-triangle.
+ The percentages of sand and clay were used in the curves of #cite(<saxton1986>, form: "prose"), which give the saturated water content and the curves of soil water potential against water content.
+ The van Genuchten equations @vangenuchten1980 were fitted to these curves and the saturated water content. This gives $alpha$, $n$ and the residual water content.
+ The saturated conductivities of all soil types are from #cite(<rawls1982>, form: "prose"). Unfortunately they are for the US textural classes, which do not correspond exactly with the British ones.
+ The values for peat are from the Tyne catchment, for the horizons OM2 to OM4 of Winter Hill (10 to 120 cm).

#figure(soil-triangle, caption: [Particle size classes and the position of the soil types in these classes]) <fig-soil-triangle>
