# Questions on the ZQ tables

How the tables of water level and discharge (reservoirs, weirs, sluices) work in the code. State of the code: `time_step_fac2`, `2ffb465` (document 1) and `438a460` (document 2). **Analysis only:
nothing in `src/` or `examples/` was changed.**

| Question | Short answer |
|:---------|:-------------|
| [How are source and destination defined?](01_current_implementation.md#source-and-destination) | The file names one face of one channel link. The destination is the link on the other side of that face. The file has no direction: in each step, the link with the higher water level is the source |
| [What are rows, columns and cells?](01_current_implementation.md#rows-columns-and-cells) | Row = water level of the source link [m above datum]. Column = operating state, named after a water level. Cell = discharge [m³/s] |
| [When does the column change?](01_current_implementation.md#choice-of-the-column) | Once a day, 24 − H hours after the start of each simulation day |
| [Where does it hook into the solver?](01_current_implementation.md#hook-in-the-solver) | In `OCQLNK`, as flow type 12. It replaces the channel equation for this one face, before the matrix is built |
| [Is the discharge of the table what flows?](01_current_implementation.md#applied-discharge) | **No.** The solver adds a term with a fixed slope. In `reservoir-ZQmodule-example`, 18 to 24 % more flows than the table gives for the levels |
| [What is not checked?](01_current_implementation.md#limits-and-missing-checks) | Mainly the position: a table on an unsuitable face is ignored without a message |
| [How is the available water limited?](01_current_implementation.md#available-water) | Not in the lookup. The solver and `OCFIX` reduce the flow afterwards. There is no lower operating limit |
| [Take the water directly from the lake?](02_direct_connections.md#impact) | Almost no effect on a full lake: lake and link differ by 1 mm. But tributaries at the outlet then pass the dam. Only needed for outflow below the bank level |
| [Remove the normal flow between lake and target?](02_direct_connections.md#removing-the-normal-flow-between-lake-and-target) | Feasible for water, prototype runs. The link must stay for its other inflows. Sediment and contaminants need much more work |
| [Connect two elements with a table of both levels and a zero floor?](02_direct_connections.md#table-connection-between-two-elements) | Feasible. Easy within the same or neighbouring grid rows; further apart only with a delay of one step |

**Proposal for new input files**

| File | Content |
|:-----|:--------|
| [`zq_file_formats.md`](zq_file_formats.md) | Formats of the connection file (YAML) and of the table files |
| [`zq_sample.yaml`](zq_sample.yaml), [`zq_tables/`](zq_tables/) | Sample, converted from `reservoir-ZQmodule-example`. Loweswater and Buttermere can close |
| [`implementation_notes.md`](implementation_notes.md) | Assessment, decisions, notes for the implementation |
