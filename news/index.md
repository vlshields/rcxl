# Changelog

## rcxl 0.1.4

- The package now sets `R_forceSymbols()` when it loads, as R-devel’s
  check asks. The exported functions behave as before.

## rcxl 0.1.3

- Cells are no longer lost from sheets that contain a filled-down
  formula. Excel stores the formula on the first cell of the fill and
  writes the others as an empty `<f t="shared" si="0"/>`. The parser
  looked for a closing `</f>` from that element and skipped to the next
  cell that had one, or to the end of the sheet, so the cells in between
  were dropped without an error or warning. A sheet could come back with
  fewer rows than it holds, or with values from different rows on the
  same line.

- Workbooks that bind the spreadsheet namespace to a prefix, writing
  `<x:row>` where Excel writes `<row>`, are now read. The Open XML SDK
  and tools built on it produce such files. Previously a fully prefixed
  workbook failed with a “sheet not found” error, and a workbook with
  only some parts prefixed was read without an error or warning but with
  wrong contents: an empty data frame for a prefixed worksheet, `NA` in
  place of text and default column names for prefixed shared strings,
  and dates left as serial numbers for prefixed styles.

- A sheet whose relationship id is written under a prefix other than
  `r:` is now resolved through the workbook relationships. Previously it
  was located by its position in the workbook, which returned a
  different sheet when the workbook order and the worksheet file
  numbering disagreed.

## rcxl 0.1.2

CRAN release: 2026-11-06

- Worker threads are now joined before an R error propagates. Previously
  an error while building text columns or parsing workbook metadata left
  them running and writing into freed memory, which could crash the
  session or corrupt data. A raw NUL byte in a cell was enough to
  trigger it.

- An `na` marker stored XML-escaped in the sheet, such as `N&amp;A` for
  `"N&A"`, or split across the rich-text runs of an inline string, is
  now matched before the column type is guessed. Previously such a cell
  counted as text, so a numeric column holding it came back as character
  instead of numeric with an NA.

- Documentation corrections. `RCXL_THREADS` overrides the 4 MB serial
  threshold rather than being bound by it, the architecture description
  no longer claims cells are decoded straight into R vectors, and the
  readxl comparison notes that `na` matches numeric cells by value.

## rcxl 0.1.1

CRAN release: 2026-10-05

- Fixed a compile failure on macOS with the macOS 11 SDK, whose stdio.h
  declares a BSD `zopen()` that collided with an internal helper of the
  same name. The helper family is now prefixed `zsrc_`.

## rcxl 0.1.0

CRAN release: 2026-09-17

- Initial CRAN release.
