#import "../../manual_common/links.typ": manual-ref

= Reservoir Module <ch-reservoir-code>

The module `ZQmod` (`src/overland_channel/ZQmod.f90`) calculates the outflow of reservoirs and weirs from tables of water level and discharge (ZQ tables). It was added in 2020. #manual-ref("theory", "ch-reservoir") describes the method, #manual-ref("setup", "ch-reservoirs") the setup and #manual-ref("user", "sec-zq-file") the format of the file.

== Connection with the other modules

+ `FROPEN` in `FRmod` opens the file under number 51 of the rundata file. If there is no file name, the variable `iszq` is false and the module is not used.
+ `FRINIT` in `FRmod` calls `ReadZQTable`, which reads all tables. It also writes them to `output_readZQTable.txt`, so that they can be checked.
+ `OCQDQ` in `OCQDQMOD` calculates the flow through each face of the elements. For each face between two links it checks whether the link and the face, seen from either side, are those of a table. If so, it sets the type of the flow to 12, for a ZQ table, and `ZQTableRef` to the number of the table.
+ For this type, `OCQLNK` in `OCmod2` calls `get_ZQTable_value`, which returns the discharge for the water level upstream, and calculates the derivative of the discharge that the solver needs.

The derivative with respect to the upstream water level is $50 dot 1.5 sqrt(d)$, where $d$ is the depth of the water above the sill (`ZQweirSill`), and the derivative with respect to the downstream level is zero. This works for the example of Crummock. The stability during sudden changes should be tested for other cases, e.g. a reservoir with a small area.

#figure(
  table(columns: (4cm, 1fr), align: left,
    table.header([Variable in `AL_D`], [Meaning]),
    [`zqd`], [unit number of the file, 51],
    [`iszq`], [true if there is a file],
    [`NoZQTables`], [number of tables],
    [`ZQTableLink`, `ZQTableFace`], [link and face of each table],
    [`ZQweirSill`], [sill level of each table],
    [`ZQTableRef`], [number of the table for the present link and face (`ZQmod` has a private variable of the same name)],
  ),
  caption: [Shared variables of the reservoir module],
) <tab-zq-variables>

== FORD pages

#figure(
  table(columns: (5.5cm, 1fr), align: left,
    table.header([Page], [Contents]),
    [module `zqmod`], [purpose, assumptions on the format of the tables, history],
    [procedure `readzqtable`], [layout of the file and how each item is used],
    [procedure `get_zqtable_value`], [choice of the column and of the row],
    [module `ocqdqmod`, procedure `ocqdq`], [types of flow between two elements],
    [module `ocmod2`, procedure `ocqlnk`], [flow between two links, derivative for ZQ tables and note on the stability],
  ),
  caption: [FORD pages on the reservoir module],
) <tab-zq-ford>
