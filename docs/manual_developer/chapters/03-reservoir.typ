#import "../../manual_common/links.typ": manual-ref

= ZQ Connections <ch-reservoir-code>

ZQ connections calculate the discharge between two channel links from tables, for example at the outlet of a lake. #manual-ref("theory", "ch-reservoir") describes the method, #manual-ref("setup", "ch-reservoirs") the setup and #manual-ref("user", "sec-zq-file") the format of the files.

== Modules

Each module uses only those above it. The modules in `src/util` contain nothing about ZQ connections.

#figure(
  table(columns: (6.2cm, 1fr), align: left,
    table.header([Module], [Contents]),
    [`src/util/mod_table2d`], [type `table2d`: table with two axes; reading, checks, interpolation with slopes],
    [`src/util/mod_field_rules`], [type `field_rules`: required and optional fields],
    [`src/util/mod_yaml`], [type `type_node`: reads a part of YAML],
    [`src/overland_channel/zq/mod_zq_gate`], [type `zq_gate`: states, selection of a state, movement, interpolation between tables],
    [`.../mod_zq_connection`], [type `zq_connection`: two elements, mode, one or two gates],
    [`.../mod_zq_input`], [reads the connection file and its tables, and collects all errors],
    [`.../mod_zq_watch`], [type `zq_watch`: counts the movements, warning for a gate that goes back and forth],
    [`.../mod_zq_network`], [all connections of the model: checks against the model, control, discharge, output, state],
  ),
  caption: [Modules of the ZQ connections],
) <tab-zq-modules>

== Connection with the other modules

`mod_zq_network` is the only one of these modules that the rest of the program uses. If there is no file under number 51 of the rundata file, `iszq` and `zq_is_active` are false.

#figure(
  table(columns: (4.2cm, 5cm, 1fr), align: left,
    table.header([Called from], [Procedure], [Effect]),
    [`FRINIT` in `FRmod`], [`zq_open`], [reads and checks all files],
    [`TMSTEP` in `rest`], [`zq_choose_goals`], [selects the states, if the step starts at the time of a check],
    [`TMSTEP` in `rest`], [`zq_step_limit`], [longest step while a gate moves],
    [`OCQDQ` in `OCQDQMOD`], [`zq_move_gates`], [moves the gates, once for each attempt of a step],
    [`OCQDQ` in `OCQDQMOD`], [`zq_on_face`, `zq_discharge`], [discharge and derivatives for a face],
    [`OCSIM` in `OCmod`], [`zq_limit_turned_flows`], [limits the discharge of a connection with two tables if the flow turns within the step],
    [`print_oc_step` in `OCmod`], [`zq_finish_step`], [checked discharges and warnings, for accepted steps only],
    [`oc_state` in `OCmod`], [`zq_state`], [state for the hotstart file and for repeated steps],
    [`FRmod`], [`zq_open_output`, `zq_add_output`, `zq_write_output`, `zq_output_state`], [regular output],
    [`extra_output` in `rest`], [`zq_print_totals`], [movements of all gates, at the end],
  ),
  caption: [Calls of `mod_zq_network`],
) <tab-zq-calls>

*Order in a step.* The states are selected before the state of the model is saved for a repeat, and the gates move after that. So a repeated step undoes the movement, but does not select again.

*Change of direction.* The discharge at the end of a step is linearised with the table for the direction at its start. If the levels cross, it becomes negative, also if the other table is closed. `OCSIM` therefore solves the matrix, compares the resulting discharge with the other table, and if it is larger, fixes it at the value of this table and solves the matrix again. This is needed in few steps only. Changing only the two water levels afterwards would be simpler, but disturbs small links beside a lake.

*Tests.* The unit tests are in `test/table2d`, `test/field_rules`, `test/yaml`, `test/zq_gate`, `test/zq_connection`, `test/zq_input`, `test/zq_watch` and `test/zq_network`. `test/zq_flap` runs an example. The examples `zq-*` test the whole.
With the environment variable `SHETRAN_TEST_ZQ=1`, the program writes the levels and discharges of every step to `zq_test.csv`, which `examples/check_zq_connections.py` evaluates.
