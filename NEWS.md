# basetable 1.5.1

Follow-ups found while updating the clinical data manipulation book for 1.5.0.

## Wrong results fixed

- File-path `aggregate()` with `fun = "n"` next to another reducer counted only non-missing values, and gave `NA` with `na.rm = FALSE`. `n` (or `length`) is now one definition in memory and in file mode: the number of rows in the group, missing values included, whatever `na.rm`.
- `transform(d, d = 1, da = 2)` failed with "formal argument matched by multiple actual arguments". The first argument is now `_data`, as in `base::transform()`, so no new column can partially match it; positional use and `data =` keep working.

## Behaviour changes

- `cardinality()` no longer counts `NA` as a distinct value, as `uniques()` and `describe()` since 1.5.0.
- `unmatchedkeys()`, `matchedkeys()` and `joinrelationship()` gain `by.x` and `by.y`, as `merge()`.
- `semimerge()` and `antimerge()` gain `na_matches = c("na", "never")`, as `merge()` (default unchanged).
- File-path `aggregate()` gains `encoding`, as `btread()`: names and text keys are converted to UTF-8.

# basetable 1.5.0

Fixes found while writing a clinical data manipulation book on basetable (#143-#148). Several
functions returned wrong results silently; those are listed first.

## Wrong results fixed

- `parsenum(x, decimal = ",")` read `"4,8"` as 48: `grouping` now defaults to `"."` when the decimal mark is `","`, and `grouping = ""` means no grouping. `parseint("72.5")` gave 72; it is now `NA` and counted by `parsefailures()`.
- `parsepercent()` divided every value by 100: it now does so only when `%` is present (`"0.239"` stays 0.239) and gains `decimal`.
- `extractnum()` glued digits across text (`"2 x 500 mg"` gave 2500, `"1,5 g"` gave 15). It now returns the first number, reads a thousands group only before exactly three digits (`"1,500"` is 1500), and gains `decimal`.
- `extractbetween()` treated its delimiters as regular expressions (`"("` matched nothing). They are literal by default (`fixed = TRUE`); no delimiters found gives `NA`.
- `startswith()`, `endswith()` and `matchestext()` anchored only the first alternative of a pattern such as `"a|b"`.
- `reorderlevels()` turned values of unlisted levels into `NA`; those levels are now kept at the end.
- `updatemerge()` used the first of duplicated `y` keys silently and let `NA` in `y` overwrite `x`. Duplicated `y` keys are now an error and `NA` values are skipped (`na.rm = TRUE`).
- `changedrows()` paired every copy of duplicated keys (32 rows from 8); duplicated keys are now an error.
- `towide()` stored factor values as integer codes; labels (and Date classes) are kept.
- `lagvalue()` and `leadvalue()` returned `n` values for inputs shorter than `n`.
- `cumedist()` was not an empirical distribution function; it now is (`c(1, 2, 2, 3)` gives 0.25 0.75 0.75 1).
- `lastby(order =)` sorted missing order values last and so picked an undated record. `NA` now sorts first in `lastby()` (`na.last = FALSE`) and last in `firstby()`, so both pick dated records.
- File-path `aggregate()` failed with "embedded nul in string" on quoted fields, and read keys such as `"007"` as 7. Keys with leading zeros are now kept as character, and `col_types` sets a key's type.
- `invalidrows()` and `assertrows()` evaluated the condition outside the caller, so local variables were not found.
- `within()` dropped columns named `expr`, `data`, `df` or `env` and reordered columns; it now keeps all of them in base order.
- `transform(d, d = 1)` partially matched `d` to the `data` argument.
- `summarytab()` counted "Missing" as a category in the p-value, printed `-0.0`, and showed numeric `by` levels in first-seen order.
- `aggregate()` and `transform(by =)` with `min`/`max` on Date or POSIXct columns returned numbers; `rowfirst()`/`rowlast()` returned character. Classes are now kept. `addmonths()`/`addyears()` with `n = NA` give `NA` instead of an error.
- `colnames()` and `rownames()` on a matrix gave `"V1"`, `"V2"` instead of the base result.

## Behaviour changes

- Missing values: `uniques()` and `describe()` no longer count `NA` as a distinct value; `freq()` and `propcount()` list `NA` last and gain `na.rm`; `cumavg()` and the other cumulative helpers gain `na.rm`; `assertcomplete()` treats blank strings as missing (`blank = TRUE`); `merge()` and `updatemerge()` gain `na_matches = c("na", "never")` (default unchanged). `assertrange()`, `assertvalues()`, `outofrange()`, `invalidrows()` and `invalidvalues()` gain `na = c("pass", "fail")`; each default keeps its previous behaviour.
- `percentrank()` is now `(rank - 1) / (n - 1)`, as in SQL.
- `week()` starts weeks on Monday by default, as `floordate(unit = "week")`; both gain `week_start` (`week_start = 7` gives the old `week()`).
- `merge(by.x =, by.y =)` runs on the engine and returns a basetable in input order.
- `overlapmerge()` suffixes duplicated `y` columns with `.y`; `rollingmerge()` and `nearestmerge()` keep the `y` time column.
- `difference()` accepts data frames (row difference).
- `separate()` splits on a literal `sep` by default (`fixed = FALSE` for a regex) and now honours `extra` and `fill`.
- `samplerows()` caps `n` at the number of rows with a warning, with or without `by`, and returns rows in input order.
- `collapselevels()` and `lump()` return a factor for a factor input; `quantilegroup()` merges tied breaks with a warning; `transpose()` keeps the input names in a `column` column.
- `compareschema()` compares classes, so a Date shows as `"Date"`, not `"double"`.
- Text: `reverse()` on a character vector reverses each string; `extract()` gives `NA` for non-matches; `locate()` returns a start/end matrix and `locateall()` a list of them; `countmatch()` is vectorised over patterns; `isurl()` accepts `www.` addresses; `similartext()` returns a similarity score in [0, 1] while `nearesttext()` returns the match.
- `repairnames(method = "unique")` only fills empty names and adds suffixes; the default is the new `"universal"` (syntactic and unique), with the same output as before.
- File-path `aggregate()` output is sorted by the `by` columns (`sort = TRUE`, as in memory).

## New arguments and features

- `aggregate()` accepts several functions, as a list or character vector, in memory and on a file path (`fun = list(mean, sd, length)` gives `v_mean`, `v_sd`, `v_n`).
- `btread()` gains `encoding`; with `header = FALSE`, `col_select` and named `col_types` match `col_names`.
- `parselogical()` gains `true` and `false` vocabularies; `parsecurrency()` handles any currency sign or code before or after the amount and gains `decimal` and `grouping`; `parsefailures()` ignores values declared in `na`.
- `normalizeunicode()` now composes or decomposes Latin characters (`form = c("NFC", "NFD")`); it was a no-op.
- `transliterate()` maps µ to u, Arabic and Persian digits, superscripts, typographic quotes and dashes to ASCII; `removeaccents()` is unchanged.
- `nearesttext()` and `similartext()` gain `maxdist`; `replacetext()` gains `all = FALSE` for the first match only; `replacecols()` accepts a function; `renamecols()` accepts a named character vector; `asserttype()` accepts `c(col = "type")`.

## Messages and help

- `assertnames()` lists the missing names; `assertcomplete()` names the columns and row count; `rbindfill()` lists every conflicting column; a `merge()` without common columns points to `crossmerge()`; the key-type error names `merge()` and both types.
- Help titles of `compareschema()`, `nearestmerge()` and `changedrows()` corrected; `equalrows()` without `by` documented as a whole-table comparison.

## Deprecated

- `cumcount()` (use `rownumber()`) and `duplicatekeys()` (use `duplicatedkeys()`) are soft-deprecated: they still work and warn only when called from the top level.

# basetable 1.4.9

- `btread(lazy = TRUE)` string columns no longer fail with "cannot access data pointer for this ALTVEC object" in `subset()`, `orderrows()`, `uniquerows()`, `count()`, `aggregate()`, `split()`, `towide()` and in joins on or carrying them (`merge()`, `semimerge()`, `antimerge()`, `matchedkeys()`, `unmatchedkeys()`). The lazy string class now realises its column when engine code asks for the data pointer, as the lazy numeric classes already did.

- `subset()`, `split()`, `within()`, `stack()`, `unstack()`, `truncate()` and `profile()` mask base/stats/utils functions when basetable is attached. As for `drop()`, `merge()` and `aggregate()` in 1.4.8, calls written for the masked functions now go to them: `subset()` on a vector or matrix, `split(df, df$g)` with a grouping vector (basetable's form is `split(df, "g")`), `within()` on a list, `stack()`/`unstack()` on a list, `truncate()` on a connection and `profile()` on a fitted model. Each gains `...` for the masked function's own arguments.

- Grouped `var` and `sd` in `aggregate()` (data frame and file-path forms) were computed with the one-pass sum-of-squares formula, which loses all precision when the mean is large relative to the spread: with values near 1e6 the result was off in the second digit, and near 1e8 it was `NaN`. They now use Welford's update on values shifted by the first value of each group, with the Chan et al. pairwise formula to combine per-thread partial results. Results match an exact two-pass computation to about 1e-15 relative error (for values near 1e12, more closely than `stats::sd()`).

# basetable 1.4.8

- `summarytab()` gains a `stat` argument for numeric variables: `"meansd"` (default, unchanged), `"medianiqr"` (median with first and third quartiles, as `stats::quantile()`) and `"minmax"`. Several can be combined, one row each.

- `drop()`, `merge()` and `aggregate()` mask `base::drop()`, `base::merge()` and `stats::aggregate()` when basetable is attached. Calls written for the base/stats versions are now passed to them: `drop(x)` without `cols`, `merge()` with base-only arguments (`by.x`, `by.y`, `no.dups`, ...), and `aggregate()` with a formula, a vector or time series, a list `by`, or `FUN`/`x`/`simplify`/... . basetable calls behave as before. `merge()` gains `...` for this.

# basetable 1.4.7

- `datediff()` help now states the direction (`x - y`, positive when `x` is later), describes the accepted inputs and `units`, and has examples. Behaviour is unchanged.

# basetable 1.4.6

- Deprecated underscore aliases (`as_basetable()` etc.) now warn only when called directly by the user, not from inside another package, so packages that still use the old names keep passing their tests.

- NAMESPACE and all help pages are now generated by roxygen2. The 34 hand-written Rd pages and the package page were converted to roxygen blocks in `R/`; the exported API is unchanged.

# basetable 1.4.5

## Renamed functions

Exported functions are now glued lowercase, with no underscores. The old names
still work but are deprecated and will be removed in a future release.

| Old name          | New name         |
|-------------------|------------------|
| `as_basetable()`  | `asbasetable()`  |
| `is_basetable()`  | `isbasetable()`  |
| `assert_cols()`   | `assertcols()`   |
| `assert_key()`    | `assertkey()`    |
| `common_names()`  | `commonnames()`  |
| `duplicated_keys()` | `duplicatedkeys()` |

# basetable 1.4.4

## Fixes

* `btread()` recycles a single `col_types` entry to every column, as
  documented. Before, `col_types = "character"` was silently ignored and every
  column was guessed. A `col_types` vector whose length is neither 1 nor the
  number of columns is now an error instead of being ignored.

* `btread()` honours a named `col_types` with one entry, such as
  `col_types = c(id = "character")`, and errors on names that are not columns.
  Before, a single named entry was ignored and unknown names were dropped.

* `aggregate()` no longer passes `na.rm = FALSE` to a custom `fun` that only
  takes `...`. `aggregate(fun = paste, collapse = " ")` appended "FALSE" to
  every value. `na.rm` still reaches `fun` when `fun` has an `na.rm` argument,
  or through `...` when `na.rm` is set explicitly.

# basetable 1.4.3

## New features

* `nest()` and `unnest()` support nested tables: `nest()` collapses each group
  into a data frame stored in a list-column, and `unnest()` expands list-columns
  back into rows.

## Performance

* `bt_default_threads()` no longer calls `parallel::detectCores()` on every
  verb (about 4 ms each); the detected core count is cached for the session.

* Indexed subsets no longer call `INTEGER()` once per row while converting the
  row index, which makes a 1e6-row indexed subset about 7x faster.

* Grouping a single integer or logical key uses a dense table instead of the
  generic byte-key hash map, which is about 18x faster on 1e6 rows.

## Fixes

* `semimerge()`, `antimerge()`, `matchedkeys()`, `unmatchedkeys()`,
  `intersectrows()` and `diffrows()` now match factor keys by label.
  Previously two factor keys were compared by their integer codes, so
  factors with different levels silently returned the wrong rows.

* `merge()` keeps a factor key a factor with the levels of `x`, plus any new
  levels of `y` for right and full joins, as `base::merge()` does. It was
  returned as character.

* `rbindfill()` keeps list-columns. They were returned as all `NA`, so
  binding nested tables from `nest()` lost their contents. Rows from an
  input without the column get `NULL` cells.

* `as_basetable()` on a subclass of `basetable` (extra classes in front of
  `"basetable"`) now returns a plain `basetable`, as `as.data.frame()` returns
  a plain data frame. It returned the object unchanged, so a subclass print
  method that called `print(as_basetable(x))` recursed forever.

* `rbindfill()` keeps a column that is a factor in every input holding it as
  a factor, with the union of levels in input order, as `base::rbind()`
  does. Factors were returned as character, including when a table without
  the column was filled with `NA`.

* `aggregate()` now recognises the native reducers (`sum`, `mean`, `min`,
  `max`, `var`, `sd`, `length`) by the function itself rather than by how
  it is spelled, so `f <- min; aggregate(..., fun = f)` gives the same
  result as `fun = min`. Before, the spelling decided the code path, so an
  all-`NA` group under `na.rm = TRUE` gave `NA` or `Inf` depending on the
  call, and a user function named `min` was replaced by the native one.

* `aggregate()` with a non-native `fun` keeps the value columns when the
  input has no rows.

* `intersectrows()` and `diffrows()` without `by` now compare whole rows on
  every column of `x`. They called `base::intersect()`/`base::setdiff()`,
  which treat a data frame as a list of columns, so they returned an empty
  or malformed table.

* `towide()` with the default `fun = NULL` now places each cell's value
  instead of counting it, so `towide(tolong(x, ...))` round-trips. Cells
  holding several values are still counted with `length()`, now with a
  message. Its argument documentation is rewritten.

# basetable 1.4.2

## Fixes

* `cleannames()` and `repairnames()` now always return syntactic column
  names. Names starting with a digit get an `x` prefix (`"2nd_col"` becomes
  `"x2nd_col"`) and reserved words are made valid, so `df$x2nd_col` works
  (#126).

* `split()` on a non-data-frame `data` argument (the classic
  `split(vector, factor)` base R idiom) now dispatches to `base::split()`
  instead of erroring. Previously `split()` unconditionally treated its
  first argument as a table, so attaching basetable broke
  `split(vector, factor)` anywhere in a session, including inside
  R Markdown/Quarto's own rendering pipeline, which calls `split()`
  unqualified internally.

# basetable 1.4.1

## New features

* `compact()` drops `NULL` elements from a list, keeping other falsy values
  (`NA`, `0`, `""`) intact. The natural companion to `map()`/`foldr()` when
  some calls legitimately return nothing (e.g. an empty API response) and the
  `NULL`s need dropping before folding or row-binding the rest.

## Fixes

* `count(sort = TRUE)` now breaks ties (groups with equal counts) by
  ascending group key instead of leaving them in the grouping engine's
  internal enumeration order. That order was never part of the documented
  contract and could silently change between `basetable` versions (it did,
  between 1.3.1 and 1.4.0, as part of the grouping-key codec work), which
  made `count(sort = TRUE)` output non-reproducible across versions for any
  workflow that samples from, or otherwise depends on, row order among tied
  counts.
* The `benchmarking` vignette no longer hard-requires memory profiling: it
  now checks `capabilities("profmem")` and falls back to timing-only
  `bench::mark()` output (dropping the memory column/plot) when
  `Rprofmem()` is unavailable, which was failing `R CMD check` on some
  r-devel build machines.

# basetable 1.4.0

## New features

* `as_basetable()` coerces a data frame, a list of equal-length columns, or a
  matrix to the `basetable` class, and `is_basetable()` tests for it. Both are
  now exported, so other packages can build directly on the `basetable` class
  instead of relying on a verb to stamp it or reaching into internals.

# basetable 1.3.2

## Documentation

* The `transliterate()` help page no longer embeds literal Greek and Cyrillic
  characters, which broke the PDF reference manual on CRAN's check machines.
  The example now builds its sample strings with `intToUtf8()`.

# basetable 1.3.1

## Dependencies

* `stringi` is no longer imported. `removeaccents()` and `transliterate()`
  were its only users; they now fold text with tables extracted verbatim
  from ICU's `Latin-ASCII` and `Any-Latin; Latin-ASCII` transliterators
  (`bench/make-translit-maps.R`), so Latin output is unchanged and Greek and
  Cyrillic match ICU except that an upper-case letter expanding to a digraph
  stays upper case. `basetable` now imports only base and recommended
  packages.

## Performance

* Equi joins (`merge()` and the inner/left cases behind it) now probe the
  build side in parallel and gather the atomic output columns on worker
  threads. On the 1e6-row reference join this moves `merge()` from roughly
  1.7x of `data.table` to about parity.
* Joins keyed on a dense integer or logical column now index the build side
  directly instead of building a dictionary or hash table, removing the probe
  pass for `merge()`, `semimerge()`, `antimerge()` and `updatemerge()` on
  such keys.
* String-keyed joins and the fused scalar-comparison filter share a tighter
  materialisation path, cutting the per-row overhead of `merge()` and
  `subset()` on character data.
* Character ordering short-circuits the general radix when the key has few
  distinct values: `orderrows()` then counts and buckets the levels directly
  rather than ranking every string.
* Core join build/probe and row-materialisation kernels reworked to reuse
  scratch buffers and drop a redundant copy, trimming time and peak
  allocation on the 1e6-row joins.
* `pick()` and `drop()` select columns by shallow reference rather than
  routing through the row materialiser, so narrowing a wide table no longer
  copies the retained column data.
* Row materialisation (`build_frame`, behind every sort, filter and the join
  fallback) now gathers each character column's source pointers on worker
  threads alongside the numeric columns, leaving only the `SET_STRING_ELT`
  walk on the R thread. On the 1e6-row `orderrows(by = c(<chr>, <num>))` this
  roughly halves the materialisation step.
* The fused `subset()` filter compacts its match list branch-free (write the
  index, advance the cursor by the 0/1 predicate) instead of a mispredicting
  `if`/`push_back`, bringing single-threaded `subset(d, x > c)` level with
  `data.table`.

# basetable 1.3.0

## New features

* `casewhen(conditions, default = NA)`: vectorised multi-branch selection.
  `conditions` is a named list of equal-length logical vectors, the same
  shape as `collapsevalues()` -- the name of the first element that is `TRUE`
  at a position is the value taken there; positions matching nothing get
  `default`. Composes inside `transform()`.

# basetable 1.2.0

## New features

* `subset()` gains a `by` argument: the predicate is then evaluated within
  each group, so aggregate references in it (`mean(x)`, `max(x)`, ...) are
  per group. Kept rows are returned in their original order. This is
  basetable's explicit answer to a grouped filter -- there is still no
  stateful `group_by()`.
* `samplerows()` and `samplefrac()` gain a `by` argument: sample `n` rows
  (capped at the group size) or a fraction of each group. Sampled rows are
  returned in their original order.

# basetable 1.1.0

basetable is now a self-contained data-manipulation package with a base-R
interface and a bundled C++ execution engine. It has no external computation
dependency. This is the first CRAN release.

## Breaking changes

* **`data.table` is no longer a dependency.** Every verb runs on basetable's
  own compiled engine. `data.table` and `dplyr` remain in
  `Suggests` only, as a comparison target in the benchmark vignette.
* **Verbs return a `basetable`** rather than a `data.table`. A `basetable` is
  an ordinary data frame with one extra class so it prints compactly and `[`
  keeps the class and defaults to `drop = FALSE`. `as.data.frame()` returns a
  plain frame. The `as =` argument of `btread()` and the file readers now
  takes `"basetable"` in place of `"data.table"`.
* **The fused file readers lost their `bt_` prefix.** `aggregate()`,
  `count()`, `uniquerows()` and `freq()` now accept a single file path as
  their first argument and route to the one-pass scan, so there is one name
  per operation whether the input is a data frame or a delimited file.
  `bt_aggregate()`, `bt_count()`, `bt_distinct()` and `bt_freq()` are removed.
* **Names coined by other packages are avoided.** The string predicates
  `contains()` / `matches()` (tidyselect selection helpers) are now
  `containstext()` / `matchestext()`; `glimpse()` (tibble) is `preview()`;
  `cummean()` (dplyr) is `cumavg()`. `distinct()` is dropped -- `uniquerows()`
  is the data-frame form and also takes a file path. The only names shared
  with `dplyr` are now `count()` and `pick()`, both read as base-style verbs.

## Native C++ engine

* All the table-shape work now runs in registered `.Call` kernels:
  projection, row subsetting, ordering, distinct and duplicate detection,
  grouping, grouped reducers (`sum`/`mean`/`min`/`max`/`var`/`sd`/`n`), all
  join kinds (equi, semi, anti, update, cross, non-equi, range, rolling),
  row-bind, and `subset()` predicate evaluation. Custom aggregation
  functions still run as ordinary R closures per group.
* A composite key codec replaces the old byte-string keys used by grouping
  and joins: numeric columns fold into one value domain, character and factor
  columns are dictionary encoded and matched by label, and a join builds one
  dictionary that its probe side reuses read-only.
* `orderrows()` sorts with a stable multi-column radix over order-preserving
  integer codes (character columns ranked in `strcmp` order) instead of a
  comparison sort; ordering is unchanged (C-locale byte order).
* `subset()` compiles a supported predicate (column and scalar references;
  `+ - * / ^ %%`; comparisons; `& | !`; unary `-`; `ifelse()`) to a small
  stack machine, with an `eval()` fallback for anything outside that grammar.
* The heavier kernels use multiple threads, controlled by `setthreads()`:
  grouped aggregation, the sort pipeline, the filter mask compaction and
  column gather, and the join membership probe.
* Delimited-file reading is native (`btread()` / `btwrite()`, memory-mapped,
  RFC 4180, threaded parsing, optional ALTREP lazy columns), and
  `aggregate()` / `count()` / `uniquerows()` / `freq()` on a file path fuse the
  parse with the grouping so unused columns are never materialised.

## Performance

Measured against `data.table` at 1e6 rows on the reference machine (Linux, 8
threads); see the `Benchmarks` vignette for the full report.

* Faster than `data.table`: `uniquerows()`, `sd` / `var` by
  group at every cardinality, `count` and `mean` by group at high
  cardinality, `semimerge()` (parity at low cardinality down to ~0.25x at
  high), `pick()` / column projection, and `subset()` on the common
  `col <op> scalar` shapes (single or `&`-joined comparisons over a numeric
  column), now evaluated and materialised in one threaded pass with no
  intermediate logical vector.
* Roughly at parity: `merge()`, `mean` by group at low cardinality,
  `rbindfill()`.
* Slower than `data.table`: string and integer `orderrows()` (~2x; the
  radix byte passes are memory-bandwidth bound). `data.table`'s parallel
  radix sort is the one operation basetable does not yet match.
* Grouped reducers accumulate in C++ without materialising intermediate
  columns, so a grouped `aggregate()` or `count()` allocates near zero where
  the other engines allocate tens of megabytes.

## New features

* `uniquerows()` also takes a single file path: a fused one-pass scan that
  returns the distinct combinations of `cols` without materialising the file.
* `rbindfill()` bulk-copies columns that already share a type across every
  input and now keeps a shared column class such as `Date`.
* `stack()` is exported and consistently returns a `basetable`, masking
  `utils::stack()` like the rest of the base-flavored API.
* `inst/benchmarks/benchmark-scale.R`: a size x cardinality harness against
  base R, `data.table` and `dplyr`.

# basetable 0.8.1

## New features

* `btread(lazy = TRUE)` now returns **character** columns as ALTREP too (not
  only integer/double), so a lazy read parses nothing until a column is
  touched. Combined with the parallel row indexer this makes "open a file"
  and "read a few columns of a wide file" faster than both `data.table::fread`
  and `vroom` (`vroom` still wins nothing here; `fread` keeps the lead only
  when every value is parsed with all threads). See `bench/RESULTS.md`.

# basetable 0.8.0

## New features

* `btread()` and `btwrite()`: a from-scratch delimited-file reader and
  writer implemented in C++ (`src/`). The reader memory-maps the file, scans
  it once for row boundaries with RFC 4180 quoting, guesses column types from
  a bounded sample, and materialises typed vectors with numeric columns
  filled by a `std::thread` pool. `btread(lazy = TRUE)` returns integer and
  double columns as ALTREP vectors that parse their column only on first
  access, which pairs well with `col_select` for wide files. `btwrite()`
  formats disjoint row ranges into private buffers in parallel. Supports
  delimiter sniffing, `col_types`, `col_select`, `na`, `comment`, `skip`,
  `n_max`, `trim_ws`, and `.gz` input. See `bench/benchmark-io.R`.

# basetable 0.7.1

## Bug fixes

* `subset(data, select = -colname)`, negative bare-symbol column selection,
  a base R `subset()` idiom, errored with "object 'colname' not found"
  instead of dropping the column. `select` was being force-evaluated as an
  ordinary argument (via `is.null(select)`/`is.character(select)`) before
  its NSE form ever got a chance to run, and the column-index mask used to
  evaluate NSE selections was unnamed. Rewritten to defer evaluation and
  build a proper named index mask, matching `select`/`subset` and
  `select = -c(a, b)` style multi-column negative selection too.

# basetable 0.7.0

## Breaking changes

* Removed `reorder()`. It was an exact duplicate of `orderrows()` (added in
  0.6.0 to replace the dplyr-named `arrange()`), and it masked
  `stats::reorder()` the same way the removed dplyr verbs masked dplyr's,
  which silently broke `ggplot2::aes(reorder(...))` for anyone with
  `basetable` attached. Use `orderrows()` instead.
* `split()`'s `keep.by` now defaults to `TRUE` (was `FALSE`), so the
  grouping column is kept in each piece by default, matching base R's
  `split()` behavior on data frames. Pass `keep.by = FALSE` for the old
  default.

## Bug fixes

* `aggregate()` no longer forces `na.rm` onto every `fun`. A custom
  summary function with no `na.rm` argument (and no `...`) previously
  errored with "unused argument"; `na.rm` is now only forwarded when
  `fun` actually accepts it.

# basetable 0.6.0

## New features

* `transform()` gained a `by` argument. When supplied, each expression in
  `...` is evaluated within every group instead of across the whole table
  (e.g. `transform(data, dev = x - mean(x), by = "g")` computes the
  deviation from each group's own mean), so the result still has one row
  per input row. Use `summaries()` when you want one row per group instead.
* `rbindfill()`'s `typeconflict` argument now does something: `"error"`
  (the default) checks every shared column across inputs up front and stops
  with a message naming the column and the conflicting types before any
  coercion happens; `"coerce"` skips the check and falls back to
  `data.table::rbindlist()`'s usual coercion.

## Breaking changes

* Removed the dplyr-named wrapper verbs added in `R/verbs.R`: `filter()`,
  `select()`, `rename()`, `arrange()`, `mutate()`, `transmute()`,
  `summarise()`/`summarize()`, `distinct()`, `slice()`, `relocate()`,
  `bind_rows()`, and `bind_cols()`. These duplicated dplyr's verb names
  exactly, which meant attaching `basetable` and `dplyr` in the same session
  could silently mask either package's verb grammar depending on load
  order. The underlying functionality already existed under base-flavored
  names and continues to be exported: use `subset()`, `pick()`, `reorder()`,
  `transform()` (with `.keep = FALSE` in place of `transmute()`),
  `summaries()`, `move()`, and `rbindfill()` instead. `bind_cols()` had no
  package-specific behavior beyond base R's `cbind()`; use `cbind()`
  directly. Two functions had no existing base-flavored equivalent and are
  now available under new names: `renamecols()` (was `rename()`) and
  `uniquerows()` (was `distinct()`).

# basetable 0.5.4

## Portability

* Made `removeaccents()` and `transliterate()` deterministic across Linux,
  Windows, and macOS by using ICU transliteration instead of the
  platform-dependent `iconv(..., "ASCII//TRANSLIT")` behavior.
* Made the complete PDF function-reference vignette build in-process so it
  can load the package from `R CMD build`'s temporary library on every
  supported platform.

# basetable 0.5.3

## Evaluation semantics

* `transform()`, `mutate()`, and `transmute()` now resolve ordinary values
  from their true calling function, including when used inside a helper.
* Fixed transform assignment when an input column is literally named
  `value`; the evaluated expression result is now assigned through a
  standard-evaluation data.table setter.

## Performance

* Removed avoidable data.frame round-trips from `filter()`, `rename()`,
  `distinct()`, `slice()`, `relocate()`, and `bind_rows()`.
* Removed duplicate return copies from transformation and ordering paths.
* Reduced `filter()` to one logical mask in the common one-expression case
  and avoided allocating an NA mask when no missing values are present.
* Added a reproducible runtime and allocated-memory benchmark at 100,000,
  1 million, and 10 million rows. At 10 million rows, filtering, grouped
  counting, and mixed ordering reach allocation parity with the equivalent
  raw data.table paths on the reference system.

## Documentation

* Expanded the data-manipulation vignette with compact pipeline, mixed-order,
  caller-scope, validation, grouped-summary, and namespace examples.
* Defined the canonical compact core and the intentional in-memory package
  boundary in the getting-started vignette.
* Documented scale benchmark methodology and reference results.

# basetable 0.5.2

## Correctness and performance

* Fixed mixed-direction multi-column ordering in `orderrows()` and every
  helper that uses the shared base ordering path.
* Routed `orderrows()` through the package's data.table-backed ordering
  implementation, removing an avoidable data.frame conversion while
  preserving input immutability.
* Added regression coverage for per-column sort directions.

# basetable 0.5.1

## CRAN submission prep

* Removed the hand-written `Author:`/`Maintainer:` fields from `DESCRIPTION`
  (they had drifted out of sync with `Authors@R`, tripping an `R CMD check
  --as-cran` NOTE); both are now derived from `Authors@R` as usual.
* Added a GitHub Actions `R-CMD-check.yaml` workflow (macOS/Windows/Ubuntu,
  release/devel/oldrel-1) and matching README badges.
* `R CMD check --as-cran` is clean apart from the two expected first-submission
  notes (new submission, unable to verify current time).

# basetable 0.5.0

Initial development cycle covering performance, correctness, documentation,
and CRAN readiness.

## Performance

* Closed the largest wrapper-overhead gaps against the data.table backend.
  `rollingmerge()` reimplemented a rolling/nearest join with a hand-rolled
  per-group R loop that measured at roughly 1500x the cost of data.table's
  native `roll=` join; it now runs at parity.
* `count()`, `duplicated_keys()`, `freq()`, `filldown()`, `fillup()`,
  `split()`, and `summarise()`/`summarize()`/`summaries()` were rewritten to
  route through data.table's native grouping instead of base-R
  `interaction()`/`table()`/`split()` idioms.
* Added `inst/benchmarks/benchmark-all.R` as a standing benchmark harness
  tracking basetable against raw data.table.

## Correctness

* Audited every one of the 250+ exported functions and added missing test
  coverage (all exported functions now have direct tests).
* Fixed real bugs found along the way, including: `floordate()`/
  `ceilingdate()`/`rounddate()` were no-ops; `denserank()` ranked by
  first-appearance order instead of sorted value; `padleft()`/`padright()`
  ignored their `pad` argument; `datediff()` ignored `units`; `dateseq()`
  errored whenever `length.out` was supplied; `parsedatetime()` dropped its
  requested time zone; `expandlevels()` prepended instead of appended new
  levels; `emptycols()` crashed on more than one row; `towide()`'s reshape
  formula was backwards; `nonequimerge()`/`rangemerge()` silently performed a
  plain equi-merge despite their names; `removeduplicates(keep = "none")`
  deleted every row instead of keeping non-duplicates; `equalrows(by =)`
  compared only the key columns; `changedrows()` had no actual
  change-detection; `changedcols()` accepted a `by` argument it never used;
  `missingness()` used a narrower "missing" definition than its sibling
  functions; `antimerge()`/`semimerge()`/`nonequimerge()` did not validate an
  empty `by`, unlike the rest of the merge family.
* Found and fixed three functions that were fully implemented and documented
  but never exported: `distinct()`, `denserank()`, `completegrid()`.

## Documentation

* Added `vignettes/functions-reference.qmd`, a Quarto-authored PDF reference
  vignette walking through every exported function with a real, runnable
  example, organized into 14 progressive sections.
* Repositioned the package's messaging around its actual goal: a teaching
  tool and base-R-to-data.table migration bridge, not a dplyr/data.table
  competitor. Documented the naming collisions this implies with
  dplyr/data.table and how to work around them.

## CRAN readiness

* `R CMD check --as-cran` passes with 0 errors/warnings (only the expected
  "New submission" NOTE).
* Added `cran-comments.md`, `CONTRIBUTING.md`, `URL`/`BugReports` fields.
