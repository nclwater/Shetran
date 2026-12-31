# File formats for ZQ connections

Two kinds of files: one **connection file** (YAML) and one **table file** (text) per state. **Status: implemented**, December 2026. The user manual, section "ZQ connections", is binding from now on.

* Sample: [`zq_sample.yaml`](zq_sample.yaml) and [`zq_tables/`](zq_tables/), converted from `examples/reservoir-ZQmodule-example` with
  [`scripts/make_zq_tables.py`](scripts/make_zq_tables.py).
* Reasons, measurements and code structure: [`implementation_notes.md`](implementation_notes.md).

## Table file

The texts on the right are explanations and not part of the file.

```
# Loweswater, outlet open                    any number of comment lines, only at the top
2 3                                          number of rows, number of columns
          120.900  121.000  125.000          levels on the side the water comes from, one per column
 119.400    0.000    4.000    4.000          level on the other side, then one discharge per column
 120.900    0.000    4.000    4.000
```

| Part | Quantity | Rule |
|:--|:--|:--|
| Column headers | Water level on the side the water **comes from** [m above datum] | Strictly increasing. No entry above the row titles, so there are exactly as many numbers as columns |
| Row titles | Water level on the **other** side [m above datum] | Strictly increasing |
| Cells | Discharge [m³/s] | At least 0. Never falling along a row **and** never falling down a column, equal neighbours are permitted. **The first column is 0** |

* **At least two rows and two columns.** If the other side has no influence, the rows are equal.
* **Separator: spaces only.** A tab is an error. Decimal point. Each row is one line of any length. Empty lines only at the end.
* All tables are checked before the program stops. The message for each table lists every place that breaks a rule.
* **An outlet that drowns or has to stop** is a [controlled connection](#controlled-connections) that checks the level of the target, with one table for each range of this level, see the [example](implementation_notes.md#drowned-outlet).
  A discharge that falls down a column is not permitted.

### Lookup

**Linear in both directions** ("bilinear"): first linear between the columns in the two neighbouring rows, then linear between these two results. With equal rows this is exactly the linear
interpolation along the row. Interpolation in one direction only would make the discharge jump whenever the other level passes a row title.

| Water level | Result |
|:--|:--|
| Column side, below the first header | 0 |
| Other side, below the first row title | The first row |
| Above the last header or row title | The last two entries are continued as a straight line. One warning per table |
| Above both | The two increases are added |

**Inside the table, the discharge never falls. Outside, it can**, if the increase in one direction gets smaller in the other direction towards the border. The program warns about such tables at the start. With equal rows it cannot happen.

### Where a table has to start

No water may leave an element that is empty. So a table starts at or above the bed (ground level for a grid cell), and its first column is 0:

| `mode` | First header (column side) | First row title (other side) |
|:--|:--|:--|
| `symmetric`: one table for both directions | At or above the **higher** bed of the two elements | At or above the **higher** bed of the two elements |
| `asymmetric`, for `forward` and `reverse`; `one_way` | At or above the bed of the element the water comes from | At or above the bed of the other element |

Checked at the start of the run, for the table of every state: fatal error. A table that starts too low empties the element in one step, it fills again in the next, and so on. In a test with 0.1 m, the model needed 4 times the steps; with 1 m, it stopped.

## Connection file

A list with one entry (`- name: …`) per connection. Tables are given relative to the folder of this file.

### All connections

| Field | Required | Content |
|:--|:--|:--|
| `name` | Yes | For messages and output. Unique, at most 60 characters |
| `source`, `target` | Yes | Element numbers, links or grid cells |
| `mode` | Yes | `symmetric`, `asymmetric` or `one_way`, see below |
| `type` | No | `uncontrolled` (default) or `controlled` |
| `replace_existing` | Yes | `true`: the table replaces the normal flow between the two elements. `false`: its discharge is added to the normal flow |
| `table` | Only `uncontrolled` | Table file |

**Not in the first version** (error "not supported yet"): `mode: one_way`, `replace_existing: false`, and grid cells as `source` or `target`.

`replace_existing: true` needs two elements with a common face. Otherwise there is no flow to replace, and the program stops with an error.

### Modes

Water always flows from the higher to the lower level.

| `mode` | Source higher | Target higher | Definitions |
|:--|:--|:--|:--|
| `symmetric` | Table | **Same table**, with the levels swapped, and the same opening | One, directly in the entry. As the present code |
| `asymmetric` | Table of `forward` | Table of `reverse` | Two, in the blocks `forward` and `reverse` |
| `one_way` | Table | No flow | One, directly in the entry |

* With `symmetric`, both elements are on the column side in turn, so the lower limits apply to both.
* `asymmetric` and `controlled`: `forward` and `reverse` each have their own check, travel time and states. They are two independent gates.
* **Transition at equal levels:** over the last 0.005 m of level difference, the discharge goes linearly from the value of the table to 0, in all modes and for all tables:

  > discharge = table · min(1, level difference / 0.005 m)

  Without it, the discharge would jump there, see [`implementation_notes.md`](implementation_notes.md#transition-at-equal-levels). The width is fixed in the code.

```yaml
- name: Weir with flap          # uncontrolled, asymmetric
  source: 37
  target: 39
  mode: asymmetric
  replace_existing: true
  forward:
    table: tables/out.txt
  reverse:
    table: tables/in.txt
```

### Other links at the source and target

**Links that join the source or target link are assumed to be there on purpose.** The program does not check or report them.

* **At the source link** (outlet link of a lake): their water raises the level of this link, passes through the table together with the water of the lake, and is held back with it if the outlet closes. It can flow into the lake.
* **At the target link:** their water raises the level on the other side. With `symmetric` or `asymmetric`, it can flow back through the table.
* **If a tributary must bypass the outlet**, it has to join the river below the target link in the channel network.
* In the sample, link 12 joins link 10, the source link of Buttermere.

### Controlled connections

Instead of `table`, for `asymmetric` once in `forward` and once in `reverse`:

| Field | Required | Content |
|:--|:--|:--|
| `check: element` | Yes | Number of the element that is checked. It may be any element |
| `check: quantity` | Yes | `water_level` [m above datum] or `discharge` [m³/s] (sum of all outflows of the element in the last completed step, including connections) |
| `check: daily_at` | One of the two | Time of the day, `HH:MM` |
| `check: interval_s` | One of the two | Time between two checks [s], whole number |
| `full_travel_s` | Yes | Time for a movement of the opening **from 0 to 1** [s]. **At least 60** |
| `opening_order` | Yes | `increasing` or `decreasing`: direction of `opening` with increasing `value` |
| `states` | Yes | List with at least 2 entries. Each has the fields `opening`, `value` and `table`, and all except the first may have `value_return` |

| Field of a state | Content | Order from state to state |
|:--|:--|:--|
| `opening` | Numbers of at least 0. 0 = closed, 1 = open. Neither has to occur, and larger numbers are permitted, e.g. 0, 1, 2, 3 for a weir with three segments | Strict, as `opening_order` says |
| `value` | **Threshold** of the checked quantity. Above it, this state is the goal | Strictly increasing |
| `value_return` | Optional, not in the first state. **Second threshold, for the way back:** if this state (or a higher one) was chosen at the last check, it is kept as long as the quantity is above `value_return`. Not above `value`. Without this field: `value` − 0.001 m for `water_level`, `value` − 0.000001 m³/s (1 ml/s) for `discharge` | Strictly increasing |
| `table` | Table file for this opening. For a closed outlet: a table with zeros | |

* **Choice at a check:** the last state whose threshold is below the checked quantity. If there is none, the first state. The threshold is `value` for states above the one chosen at the last check, and `value_return` for this one and those below it.
* **Two thresholds, up and down.** They stop a gate from opening and closing all the time while the level stays at the threshold. In the example below, the outlet opens above 120.90 m, and then stays open until the level is at or below 120.85 m. The
  default is only a protection against rounding. A real operating rule should state both values. `value_return` equal to `value` means one threshold for both ways.
* **Movement:** if a threshold has been crossed, the opening starts to move towards the new state.
* **Time step:** as long as an opening moves, the step is shorter than `full_travel_s`.
* **Start of the run:** the state follows from the initial value, without travel time and only with `value`. For `discharge`, there is no last step yet. The value counts as 0, so the run starts in the first state.
* **Warning** if a gate goes back and forth 10 times in a row, each time at most 2 checks after the last.

**Travel time.** `full_travel_s` always refers to a change of the opening by 1, whatever the openings of the states are:

> duration of a movement = |new opening − present opening| · `full_travel_s`

| Movement, with `full_travel_s: 1800` | Duration |
|:--|--:|
| 0 → 1 (Loweswater, Buttermere) | 1800 s |
| 1 → 0.333 (Crummock) | 1201 s |
| 0 → 3 (three segments, one after the other) | 5400 s |

**Interpolation in three dimensions.** The tables of the states are layers of one table with three axes: level on the side the water comes from, level on the other side, and **present opening**. The discharge is linear in all
three. So it changes gradually from one table to the next while the opening moves, instead of jumping at the check. Between two checks without a movement, exactly one table is used.

**Time of the check**

| | Condition | Otherwise |
|:--|:--|:--|
| `daily_at` | The time from the start of the simulation to the first check, **and** 24 h, are multiples of `TMAX` (FR20) | Fatal error |
| `interval_s` | A multiple of `TMAX`, or `TMAX` is a multiple of it | Fatal error |
| `interval_s` below `TMAX` | | `TMAX` is reduced to the interval for the **whole simulation**. Warning in the PRI file and on the command line |

Example of an outlet that closes when the lake falls to its crest:

```yaml
- name: Loweswater
  source: 38
  target: 36
  mode: symmetric
  replace_existing: true
  type: controlled
  check:
    element: 38
    quantity: water_level
    daily_at: 12:00
  full_travel_s: 1800
  opening_order: increasing
  states:
    - opening: 0.0
      value: 119.40
      table: tables/closed.txt
    - opening: 1.0
      value: 120.90              # opens above this level
      value_return: 120.85       # closes at or below this level
      table: tables/open.txt
```

### Required and optional fields

Which fields are needed depends on `mode` and `type`. Every other field is an error, also one that belongs to another `mode` or `type`:

| Where | Required | Exactly one of | Optional |
|:--|:--|:--|:--|
| Connection, always | `name`, `source`, `target`, `mode`, `replace_existing` | | `type` |
| … `asymmetric` | `forward`, `reverse` | | |
| … `uncontrolled`; with `asymmetric` in `forward` and in `reverse` | `table` | | |
| … `controlled`; with `asymmetric` in `forward` and in `reverse` | `check`, `full_travel_s`, `opening_order`, `states` | | |
| `check` | `element`, `quantity` | `daily_at`, `interval_s` | |
| Each entry of `states` | `opening`, `value`, `table` | | `value_return`, not in the first entry |

A field that occurs twice in the same block is an error, too. The message names both lines.

### Permitted YAML

The file is valid YAML, but only a part of YAML is permitted, because the reader of SHETRAN (`mod_yaml`) reads no more than that. The rest is an error, for the syntax with the line number.

| Permitted | Not permitted |
|:--|:--|
| Fields (`key: value`), blocks (`key:` and indented lines), lists with `- ` | Lists and blocks in one line: `[1, 2]`, `{a: 1}` |
| Texts and numbers **without quotes** | Quotes (`"`, `'`) |
| Indentation with spaces | Tabs in the indentation |
| `true`, `false` | `yes`, `no`, `on`, `off` |
| Comments: `#` at the start of a line or after a space | Anchors (`&`, `*`), texts over several lines, several documents |

* **Numbers** have a decimal point. A comma is an error.
* **`daily_at: 12:00` in other programs:** some read it as the number 720 (tested with PyYAML), i.e. minutes. SHETRAN reads the text.
* **Line ends** of Windows and Linux are both accepted.
* **Paths:** write `/` on all systems. A `\` is converted to `/`. Upper and lower case must match the file name, otherwise the model stops on Linux. Absolute paths work, but not on another computer.
