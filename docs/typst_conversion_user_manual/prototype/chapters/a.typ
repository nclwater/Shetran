#import "../template.typ": *
= Data input <ch-input>
Running text in portrait.
#landscape[
== Frame Module <sec-frame>
#record("FR7b", format: "(*)", repeat: [NY (#line-ref("FR3"))], only-if: [see #line-ref("SY11")], notes: [Ignored if #line-ref("FR25") says so. The frame component and the basic flow modules are automatically run for every simulation. The bank and snowmelt flow components may be omitted if not required.], vars: (JSYEAR: [Start year for sediment simulation.], JSMTH: [Start month.], IAOUT: [\= 1 gives a "molecular" print at DTAO intervals where all results for each point are printed together. Results at all model points are obtained.]))[JSYEAR, JSMTH]
#record("FR3", format: "(*)")[NX, NY]
#record("FR25", format: "(2I6,4G12.6/12X,3G12.6,I12)")[BEXSM]
#figure(kind: image, rect(width: 60%, height: 3cm)[placeholder], caption: [Specification of grid size]) <fig-grid>
#figure(table(columns: 2)[a][b], caption: [Flow codes]) <tab-codes>
#figure(kind: image, raw(block: true, "item\nNUMBER^1"), caption: [Listing]) <fig-listing>
]
Portrait again.
