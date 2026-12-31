# ZQ connections: errors in the input

Every connection has one or two errors. SHETRAN lists all of them in the PRI file, and stops before the first step.

Base model: `change-zq-derivative`.

## Expected signature

| Connection | Error | Number |
|:-----|:-------|--:|
| Crummock | The checked element 999 does not exist | 1083 |
| Crummock | The daily check at 12:30 does not fit the longest step (1 h) | 1085 |
| Loweswater | Links 38 and 10 have no common face | 1083 |
| Buttermere | The table starts at 102 m, 1 m below the bed of link 10 | 1083 |
| Buttermere, second outlet | The flow between links 9 and 10 is replaced twice | 1083 |

These errors concern the model. They are looked for when the files themselves are correct. Wrong fields, numbers and tables are listed in the
same way, see the unit tests `zq_input` and `table2d`.

The run stops with an error (exit code 1).
