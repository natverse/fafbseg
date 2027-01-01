# Update or append rows in a flytable database

`flytable_select_options` returns the option names currently defined for
one or more single- or multiple-select columns.

`flytable_add_select_options` adds one or more new options to a single-
or multiple-select column's vocabulary.

`flytable_update_rows` updates existing rows in a table, returning
`TRUE` on success.

`flytable_append_rows` appends data to an existing table, returning
`TRUE` on success. You do not need a `_id` column as part of your input
for this to work.

`flytable_nrow` returns the number or rows in one or more flytable
tables using a SQL `COUNT` query.

## Usage

``` r
flytable_select_options(table, col = NULL, base = NULL)

flytable_add_select_options(table, col, options, base = NULL)

flytable_update_rows(
  df,
  table,
  base = NULL,
  append_allowed = TRUE,
  chunksize = 1000L,
  multi_select_cols = NULL,
  allow_new_options = FALSE,
  ...
)

flytable_append_rows(
  df,
  table,
  base = NULL,
  chunksize = 1000L,
  multi_select_cols = NULL,
  allow_new_options = FALSE,
  ...
)

flytable_nrow(table, base = NULL)
```

## Arguments

- table:

  Character vector naming a table

- col:

  Character vector of single- or multiple-select column name(s). The
  default `NULL` returns options for every such column in the table.

- base:

  Character vector naming a seatable base (recommended) or a `Base`
  object returned by `flytable_base` (expert use).

- options:

  Character vector of new option name(s) to add.

- df:

  A data.frame containing the data to upload including an `_id` column
  that can identify each row in the remote table.

- append_allowed:

  Whether rows without row identifiers can be appended.

- chunksize:

  To split large requests into smaller ones with max this many rows.

- multi_select_cols:

  Character vector of column names to treat as multiple-select
  (list-per-cell) columns. The default `NULL` auto-detects these from
  the table's column metadata.

- allow_new_options:

  When a multi-select value is not already a defined option for its
  column, whether to add it automatically (via
  `flytable_add_select_options`) rather than raising an error.

- ...:

  Additional arguments passed to
  [`pbsapply`](https://peter.solymos.org/pbapply/reference/pbapply.html)
  which might include `cl=2` to specify a number of parallel jobs to
  run.

## Value

`flytable_select_options` a named list of character vectors (one per
column) giving that column's currently defined option names.

`flytable_add_select_options` the response from the seatable API,
invisibly.

Logical indicating success, invisibly (failures will normally cause
premature termination with errors written to the console).

## Details

seatable automatically maintains a unique id for each row in a `_id`
column. This is returned by flytable_query and friends. If you modify
data and then want to update again, you need to keep the column
containing this row `_id`.

You do not need to provide this `_id` column when appending new rows.
Indeed you will get a warning when doing so.

The `chunksize` argument is required because it seems that there is a
maximum of 1000 rows per update action.

Multiple-select columns (e.g. `initials`, `annotator`) need special
handling: seatable expects a genuine list of option names per cell,
otherwise it silently creates a new bogus option out of whatever string
it was given. By default any column that seatable reports as type
`"multiple-select"` is auto-detected and routed through this
list-per-cell path; pass `multi_select_cols` explicitly to override
detection. A plain scalar value (e.g. `"AB"`, or a comma-joined
`"AB,CD"`) is accepted as shorthand and split on commas – symmetric with
how a multi-select cell reads back by default – or you can supply a
list-column directly (e.g. `I(list(c("AB","CD")))`), which is also how
you write a literal option name that itself contains a comma (a
list-column cell is taken verbatim, not split). Either way every
resulting value is checked against the column's existing option
vocabulary and rejected (by default) unless it is already a known option
– see `allow_new_options` and `flytable_add_select_options`.

## Dates and times

fafbseg treats every date you store in flytable as a UTC time. Date
columns come back as `POSIXct` in UTC, and a time you write comes back
as the same instant whatever the time of year.

- **Reading date columns.** A date cell holds a clock time with no time
  zone. Since FlyTable 6 the server adds the offset of its own zone,
  London, to each value it returns, e.g. `2025-07-15T12:00:00+01:00` in
  summer and `2025-01-15T12:00:00Z` in winter. That offset is ignored:
  the clock digits are read as UTC, so both of these read back as 12:00
  UTC. Date-only columns read back as midnight UTC on the stored day.

- **System columns.** `_ctime` and `_mtime` are set by the server at the
  moment a row is created or changed, so their offset is honoured and
  they are true UTC instants.

- **Writing.** `flytable_update_rows` and `flytable_append_rows` convert
  `POSIXct` and `POSIXlt` columns to UTC and send them without a zone,
  so a time in any time zone (e.g. `Europe/London`) is stored as its UTC
  clock time. `Date` columns are sent as `YYYY-MM-DD`. Character columns
  are sent as they are: write them as UTC with no zone, e.g.
  `"2025-07-15 11:00:00"`. Do not add `Z` or an offset, because the
  server converts such values to London time and in summer they would
  read back an hour late.

- **Web interface.** Times typed into the flytable web page are stored
  as typed, so enter them in UTC, not in local summer time.

Two limits remain. Date columns store minutes at most, so seconds are
dropped. And a time between 01:00 and 01:59 UTC on the last Sunday in
March does not exist as a London clock time, so the server stores it an
hour later.

## See also

Other flytable:
[`flytable-queries`](https://natverse.org/fafbseg/reference/flytable-queries.md),
[`flytable_cached_table()`](https://natverse.org/fafbseg/reference/flytable_cached_table.md),
[`flytable_list_selected()`](https://natverse.org/fafbseg/reference/flytable_list_selected.md),
[`flytable_login()`](https://natverse.org/fafbseg/reference/flytable_login.md)

## Examples

``` r
# \donttest{
flytable_select_options("testfruit", "initials")
#> $initials
#>   [1] "AB"                                         
#>   [2] "CD"                                         
#>   [3] "EF"                                         
#>   [4] "zztest-allow-new-options"                   
#>   [5] "zztest-allow-new-options-20260806090909.154"
#>   [6] "zztest-allow-new-options-20260806091008.674"
#>   [7] "zztest-allow-new-options-20260806091133.306"
#>   [8] "zztest-allow-new-options-20260806091256.771"
#>   [9] "zztest-allow-new-options-20260806234705.956"
#>  [10] "zztest-allow-new-options-20260806231622.141"
#>  [11] "zztest-allow-new-options-20260806231952.238"
#>  [12] "zztest-allow-new-options-20260806232219.920"
#>  [13] "zztest-allow-new-options-20260807033343.576"
#>  [14] "zztest-allow-new-options-20260807033546.735"
#>  [15] "zztest-allow-new-options-20260807033645.979"
#>  [16] "zztest-allow-new-options-20260807050451.091"
#>  [17] "zztest-allow-new-options-20260807050706.787"
#>  [18] "zztest-allow-new-options-20260807050942.710"
#>  [19] "zztest-allow-new-options-20260807113708.958"
#>  [20] "zztest-allow-new-options-20260807113935.288"
#>  [21] "zztest-allow-new-options-20260807114015.189"
#>  [22] "zztest-allow-new-options-20260807115513.688"
#>  [23] "zztest-allow-new-options-20260807115614.215"
#>  [24] "zztest-allow-new-options-20260807115908.771"
#>  [25] "zztest-allow-new-options-20260807121608.172"
#>  [26] "zztest-allow-new-options-20260807121611.270"
#>  [27] "zztest-allow-new-options-20260807140539.235"
#>  [28] "zztest-allow-new-options-20260807140803.047"
#>  [29] "zztest-allow-new-options-20260807140857.255"
#>  [30] "zztest-allow-new-options-20260807144305.796"
#>  [31] "zztest-allow-new-options-20260807212759.498"
#>  [32] "zztest-allow-new-options-20260807225902.752"
#>  [33] "zztest-allow-new-options-20260807230734.014"
#>  [34] "zztest-allow-new-options-20260807225231.885"
#>  [35] "zztest-allow-new-options-20260807225419.575"
#>  [36] "zztest-allow-new-options-20260807232417.812"
#>  [37] "zztest-allow-new-options-20260807232455.095"
#>  [38] "zztest-allow-new-options-20260807232548.869"
#>  [39] "zztest-allow-new-options-20260807232708.903"
#>  [40] "zztest-allow-new-options-20260807232725.355"
#>  [41] "zztest-allow-new-options-20260808065126.205"
#>  [42] "zztest-allow-new-options-20260808065205.990"
#>  [43] "zztest-allow-new-options-20260808065257.394"
#>  [44] "zztest-allow-new-options-20260808103814.458"
#>  [45] "zztest-allow-new-options-20260808104049.749"
#>  [46] "zztest-allow-new-options-20260808094324.660"
#>  [47] "zztest-allow-new-options-20260808094730.510"
#>  [48] "zztest-allow-new-options-20260808094739.780"
#>  [49] "zztest-allow-new-options-20260808095218.329"
#>  [50] "zztest-allow-new-options-20260808095305.148"
#>  [51] "zztest-allow-new-options-20260808095413.678"
#>  [52] "zztest-allow-new-options-20260808101748.882"
#>  [53] "zztest-allow-new-options-20260808102030.663"
#>  [54] "zztest-allow-new-options-20260808102204.856"
#>  [55] "zztest-allow-new-options-20260808112719.490"
#>  [56] "zztest-allow-new-options-20260808112747.510"
#>  [57] "zztest-allow-new-options-20260808112810.012"
#>  [58] "zztest-allow-new-options-20260808112903.209"
#>  [59] "zztest-allow-new-options-20260808112928.692"
#>  [60] "zztest-allow-new-options-20260808113020.653"
#>  [61] "zztest-allow-new-options-20260809065301.314"
#>  [62] "zztest-allow-new-options-20260809065453.320"
#>  [63] "zztest-allow-new-options-20260809065609.011"
#>  [64] "zztest-allow-new-options-20260809075447.796"
#>  [65] "zztest-allow-new-options-20260809075523.781"
#>  [66] "zztest-allow-new-options-20260809075658.552"
#>  [67] "zztest-allow-new-options-20260809075830.983"
#>  [68] "zztest-allow-new-options-20260809092708.481"
#>  [69] "zztest-allow-new-options-20260809093012.036"
#>  [70] "zztest-allow-new-options-20260809093217.582"
#>  [71] "zztest-allow-new-options-20260812001931.031"
#>  [72] "zztest-allow-new-options-20260812002217.474"
#>  [73] "zztest-allow-new-options-20260812002435.287"
#>  [74] "zztest-allow-new-options-20260812031954.953"
#>  [75] "zztest-allow-new-options-20260812032300.810"
#>  [76] "zztest-allow-new-options-20260812032308.731"
#>  [77] "zztest-allow-new-options-20260812221128.236"
#>  [78] "zztest-allow-new-options-20260812221144.298"
#>  [79] "zztest-allow-new-options-20260812223035.286"
#>  [80] "zztest-allow-new-options-20260812223146.577"
#>  [81] "zztest-allow-new-options-20260812223432.979"
#>  [82] "zztest-allow-new-options-20260816184734.908"
#>  [83] "zztest-allow-new-options-20260816184958.189"
#>  [84] "zztest-allow-new-options-20260816185014.716"
#>  [85] "zztest-allow-new-options-20260816192827.686"
#>  [86] "zztest-allow-new-options-20260816193150.040"
#>  [87] "zztest-allow-new-options-20260816193225.885"
#>  [88] "zztest-allow-new-options-20260816193303.616"
#>  [89] "zztest-allow-new-options-20260816193412.222"
#>  [90] "zztest-allow-new-options-20260816193445.800"
#>  [91] "zztest-allow-new-options-20260817010320.436"
#>  [92] "zztest-allow-new-options-20260817010321.403"
#>  [93] "zztest-allow-new-options-20260817010713.416"
#>  [94] "zztest-allow-new-options-20260820021309.256"
#>  [95] "zztest-allow-new-options-20260820021638.059"
#>  [96] "zztest-allow-new-options-20260820021718.711"
#>  [97] "zztest-allow-new-options-20260820025806.295"
#>  [98] "zztest-allow-new-options-20260820030217.720"
#>  [99] "zztest-allow-new-options-20260820030231.299"
#> [100] "zztest-allow-new-options-20260820124656.207"
#> [101] "zztest-allow-new-options-20260820124910.579"
#> [102] "zztest-allow-new-options-20260820125133.768"
#> [103] "zztest-allow-new-options-20260820131311.653"
#> [104] "zztest-allow-new-options-20260820131400.413"
#> [105] "zztest-allow-new-options-20260820131444.093"
#> [106] "zztest-allow-new-options-20260820132317.456"
#> [107] "zztest-allow-new-options-20260820132605.010"
#> [108] "zztest-allow-new-options-20260820132920.675"
#> [109] "zztest-allow-new-options-20260821153913.605"
#> [110] "zztest-allow-new-options-20260821154101.017"
#> [111] "zztest-allow-new-options-20260821154108.802"
#> [112] "zztest-allow-new-options-20260821161937.281"
#> [113] "zztest-allow-new-options-20260821162037.940"
#> [114] "zztest-allow-new-options-20260821162116.928"
#> [115] "zztest-allow-new-options-20260821162317.343"
#> [116] "zztest-allow-new-options-20260821165642.086"
#> [117] "zztest-allow-new-options-20260821165651.570"
#> [118] "zztest-allow-new-options-20260821170044.509"
#> [119] "zztest-allow-new-options-20260911161212.386"
#> [120] "zztest-allow-new-options-20260911161333.826"
#> [121] "zztest-allow-new-options-20260911161641.739"
#> [122] "zztest-allow-new-options-20260911174721.681"
#> [123] "zztest-allow-new-options-20260911192554.314"
#> [124] "zztest-allow-new-options-20260911192658.922"
#> [125] "zztest-allow-new-options-20260911192859.952"
#> [126] "zztest-allow-new-options-20260911225009.906"
#> [127] "zztest-allow-new-options-20260911225050.170"
#> [128] "zztest-allow-new-options-20260911225108.615"
#> [129] "zztest-allow-new-options-20260914143724.117"
#> [130] "zztest-allow-new-options-20260914144017.139"
#> [131] "zztest-allow-new-options-20260914152527.329"
#> [132] "zztest-allow-new-options-20260914224220.108"
#> [133] "zztest-allow-new-options-20260914224256.229"
#> [134] "zztest-allow-new-options-20260914224420.153"
#> [135] "zztest-allow-new-options-20260915231817.956"
#> [136] "zztest-allow-new-options-20260915231848.797"
#> [137] "zztest-allow-new-options-20260915232129.161"
#> [138] "zztest-allow-new-options-20260916032204.734"
#> [139] "zztest-allow-new-options-20260916032218.115"
#> [140] "zztest-allow-new-options-20260916032355.693"
#> [141] "zztest-allow-new-options-20260916063422.502"
#> [142] "zztest-allow-new-options-20260916063851.006"
#> [143] "zztest-allow-new-options-20260916063928.071"
#> [144] "zztest-allow-new-options-20260916074802.173"
#> [145] "zztest-allow-new-options-20260916074910.948"
#> [146] "zztest-allow-new-options-20260916075233.234"
#> [147] "zztest-allow-new-options-20260916080135.724"
#> [148] "zztest-allow-new-options-20260916080426.485"
#> [149] "zztest-allow-new-options-20260916080501.763"
#> [150] "zztest-allow-new-options-20260919050408.506"
#> [151] "zztest-allow-new-options-20260919050439.379"
#> [152] "zztest-allow-new-options-20260919050752.535"
#> [153] "zztest-allow-new-options-20260919055218.214"
#> [154] "zztest-allow-new-options-20260919055329.206"
#> [155] "zztest-allow-new-options-20260919055355.435"
#> [156] "zztest-allow-new-options-20260919183842.360"
#> [157] "zztest-allow-new-options-20260919184346.799"
#> [158] "zztest-allow-new-options-20260919184351.243"
#> [159] "zztest-allow-new-options-20260921125348.011"
#> [160] "zztest-allow-new-options-20260921125641.943"
#> [161] "zztest-allow-new-options-20260921125700.358"
#> [162] "zztest-allow-new-options-20260921142550.170"
#> [163] "zztest-allow-new-options-20260921142716.859"
#> [164] "zztest-allow-new-options-20260921142814.415"
#> [165] "zztest-allow-new-options-20260921161657.476"
#> [166] "zztest-allow-new-options-20260921162043.113"
#> [167] "zztest-allow-new-options-20260921162119.845"
#> [168] "zztest-allow-new-options-20260921185032.366"
#> [169] "zztest-allow-new-options-20260921185220.270"
#> [170] "zztest-allow-new-options-20260921185224.099"
#> [171] "zztest-allow-new-options-20260922152319.991"
#> [172] "zztest-allow-new-options-20260922152402.694"
#> [173] "zztest-allow-new-options-20260922152428.704"
#> [174] "zztest-allow-new-options-20260922190157.977"
#> [175] "zztest-allow-new-options-20260922190428.240"
#> [176] "zztest-allow-new-options-20260922190853.712"
#> [177] "zztest-allow-new-options-20260925200637.582"
#> [178] "zztest-allow-new-options-20260925201019.997"
#> [179] "zztest-allow-new-options-20260925201634.400"
#> [180] "zztest-allow-new-options-20260925204612.179"
#> [181] "zztest-allow-new-options-20260925204645.467"
#> [182] "zztest-allow-new-options-20260925204923.651"
#> [183] "zztest-allow-new-options-20260925214411.223"
#> [184] "zztest-allow-new-options-20260925214724.976"
#> [185] "zztest-allow-new-options-20260925214931.875"
#> [186] "zztest-allow-new-options-20260925223842.842"
#> [187] "zztest-allow-new-options-20260925224205.025"
#> [188] "zztest-allow-new-options-20260925224224.773"
#> [189] "zztest-allow-new-options-20260925225203.944"
#> [190] "zztest-allow-new-options-20260925225455.167"
#> [191] "zztest-allow-new-options-20260925225756.387"
#> [192] "zztest-allow-new-options-20260925225829.442"
#> [193] "zztest-allow-new-options-20260925225839.497"
#> [194] "zztest-allow-new-options-20260925230008.923"
#> [195] "zztest-allow-new-options-20260926035517.512"
#> [196] "zztest-allow-new-options-20260926035825.021"
#> [197] "zztest-allow-new-options-20260926035929.249"
#> [198] "zztest-allow-new-options-20260926040001.539"
#> [199] "zztest-allow-new-options-20260926040015.048"
#> [200] "zztest-allow-new-options-20260926040125.626"
#> [201] "zztest-allow-new-options-20260926040324.071"
#> [202] "zztest-allow-new-options-20260926040452.586"
#> [203] "zztest-allow-new-options-20260927112411.709"
#> [204] "zztest-allow-new-options-20260927112445.116"
#> [205] "zztest-allow-new-options-20260927112822.580"
#> [206] "zztest-allow-new-options-20260927235925.918"
#> [207] "zztest-allow-new-options-20260928000129.311"
#> [208] "zztest-allow-new-options-20260928000221.218"
#> [209] "zztest-allow-new-options-20260928140920.783"
#> [210] "zztest-allow-new-options-20260928141304.716"
#> [211] "zztest-allow-new-options-20260928141408.097"
#> [212] "zztest-allow-new-options-20261002161130.065"
#> [213] "zztest-allow-new-options-20261002161500.848"
#> [214] "zztest-allow-new-options-20261002162417.307"
#> [215] "zztest-allow-new-options-20261002190849.979"
#> [216] "zztest-allow-new-options-20261002190855.536"
#> [217] "zztest-allow-new-options-20261002191250.624"
#> [218] "zztest-allow-new-options-20261002192639.714"
#> [219] "zztest-allow-new-options-20261002192856.388"
#> [220] "zztest-allow-new-options-20261002193108.838"
#> [221] "zztest-allow-new-options-20261028194505.631"
#> [222] "zztest-allow-new-options-20261028194901.276"
#> [223] "zztest-allow-new-options-20261029110617.004"
#> [224] "zztest-allow-new-options-20261029110940.109"
#> [225] "zztest-allow-new-options-20261029110957.099"
#> [226] "zztest-allow-new-options-20261105001615.987"
#> [227] "zztest-allow-new-options-20261105001753.985"
#> [228] "zztest-allow-new-options-20261105001926.396"
#> [229] "zztest-allow-new-options-20261105095248.428"
#> [230] "zztest-allow-new-options-20261105095323.438"
#> [231] "zztest-allow-new-options-20261105101440.683"
#> [232] "zztest-allow-new-options-20261106072026.622"
#> [233] "zztest-allow-new-options-20261106072035.863"
#> [234] "zztest-allow-new-options-20261106072425.752"
#> [235] "zztest-allow-new-options-20261106072511.946"
#> [236] "zztest-allow-new-options-20261106072532.537"
#> [237] "zztest-allow-new-options-20261106072603.988"
#> [238] "zztest-allow-new-options-20261106081749.934"
#> [239] "zztest-allow-new-options-20261106082014.550"
#> [240] "zztest-allow-new-options-20261106082349.143"
#> [241] "zztest-allow-new-options-20261106082428.524"
#> [242] "zztest-allow-new-options-20261106082722.081"
#> [243] "zztest-allow-new-options-20261106082926.381"
#> [244] "zztest-allow-new-options-20261110013700.592"
#> [245] "zztest-allow-new-options-20261110014047.510"
#> [246] "zztest-allow-new-options-20261110014048.951"
#> [247] "zztest-allow-new-options-20261110132100.810"
#> [248] "zztest-allow-new-options-20261110132425.432"
#> [249] "zztest-allow-new-options-20261110132436.811"
#> [250] "zztest-allow-new-options-20261114141810.417"
#> [251] "zztest-allow-new-options-20261114142015.679"
#> [252] "zztest-allow-new-options-20261114143751.607"
#> [253] "zztest-allow-new-options-20261114144326.591"
#> [254] "zztest-allow-new-options-20261114144734.439"
#> [255] "zztest-allow-new-options-20261117190136.669"
#> [256] "zztest-allow-new-options-20261117190823.215"
#> [257] "zztest-allow-new-options-20261117191104.497"
#> [258] "zztest-allow-new-options-20261119172914.475"
#> [259] "zztest-allow-new-options-20261119173229.203"
#> [260] "zztest-allow-new-options-20261119173638.396"
#> [261] "zztest-allow-new-options-20261119185432.388"
#> [262] "zztest-allow-new-options-20261119185508.289"
#> [263] "zztest-allow-new-options-20261119185826.922"
#> [264] "zztest-allow-new-options-20261225214802.743"
#> [265] "zztest-allow-new-options-20261225214934.765"
#> [266] "zztest-allow-new-options-20261225215009.125"
#> [267] "zztest-allow-new-options-20261226033709.717"
#> [268] "zztest-allow-new-options-20261226034412.986"
#> [269] "zztest-allow-new-options-20261226034629.829"
#> [270] "zztest-allow-new-options-20261226104231.570"
#> [271] "zztest-allow-new-options-20261226104652.587"
#> [272] "zztest-allow-new-options-20261226104716.191"
#> [273] "zztest-allow-new-options-20270101095215.516"
#> [274] "zztest-allow-new-options-20270101095324.765"
#> [275] "zztest-allow-new-options-20270101095954.825"
#> [276] "zztest-allow-new-options-20270101100245.859"
#> [277] "zztest-allow-new-options-20270101100443.366"
#> [278] "zztest-allow-new-options-20270101100849.416"
#> [279] "zztest-allow-new-options-20270101101946.840"
#> [280] "zztest-allow-new-options-20270101102151.307"
#> [281] "zztest-allow-new-options-20270101102256.628"
#> [282] "zztest-allow-new-options-20270101102512.999"
#> [283] "zztest-allow-new-options-20270101102541.411"
#> [284] "zztest-allow-new-options-20270101102620.499"
#> [285] "zztest-allow-new-options-20270101114919.849"
#> [286] "zztest-allow-new-options-20270101115031.807"
#> [287] "zztest-allow-new-options-20270101115303.960"
#> [288] "zztest-allow-new-options-20270101120139.856"
#> [289] "zztest-allow-new-options-20270101120626.638"
#> [290] "zztest-allow-new-options-20270101120816.091"
#> 
# }
if (FALSE) { # \dontrun{
flytable_add_select_options("testfruit", "initials", "AN")
} # }
if (FALSE) { # \dontrun{
fruit=flytable_list_rows('testfruit')
flytable_update_rows(table='testfruit', fruit[1:2, c(1,4:6)])

# writing a multiple-select column
flytable_update_rows(table='testfruit',
  data.frame(row_id=fruit$`_id`[1], initials=I(list(c("AB","CD")))))
} # }
if (FALSE) { # \dontrun{
flytable_append_rows(table="testfruit",
  data.frame(fruitname='lemon', person='David', nid=4))
} # }
```
