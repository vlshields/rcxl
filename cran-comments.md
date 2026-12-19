## Patch release 0.1.3

This release fixes three bugs in how worksheets are read. Each could return
wrong data without an error or warning, and each has regression tests.

* Cells are no longer lost from sheets that contain a filled-down formula.
  Excel writes the dependent cells of such a fill with an empty
  `<f t="shared" si="0"/>` element. In 0.1.2 the parser searched for a
  closing `</f>` from that element and skipped every cell up to the next
  formula that had one, or to the end of the sheet.

* Workbooks that bind the spreadsheet namespace to a prefix (`<x:row>` where
  Excel writes `<row>`), as the Open XML SDK does, are now read. In 0.1.2 a
  fully prefixed workbook failed with a "sheet not found" error, and a
  partly prefixed one was read with wrong contents.

* A sheet whose relationship id is written under a prefix other than `r:` is
  now resolved through the workbook relationships. In 0.1.2 it was located
  by its position in the workbook, which could return a different sheet.

## Test environments

* local: Debian GNU/Linux 13 (trixie), R 4.5.0
* win-builder: Windows Server 2022 x64, R 4.6.2 (release) and R 4.5.3
  (oldrelease)
* GitHub Actions: macOS (R release), Windows (R release), Ubuntu (R devel,
  release, and oldrel-1), all with --as-cran

The mac-builder service was unavailable at the time of submission, so macOS
was checked via GitHub Actions instead.

The full test suite was also run locally under valgrind and on a build with
the address and undefined-behaviour sanitizers, with no reports.

## R CMD check results

0 errors | 0 warnings | 0 notes

The local check alone adds one NOTE from the future file timestamps check,
"unable to verify current time". It does not appear on win-builder.

The incoming feasibility check may report "decompressors" in DESCRIPTION as
possibly misspelled. It is spelled correctly; it is the plural of
"decompressor" and refers to the two bundled decompression libraries ('miniz'
and 'libdeflate').

## Bundled source

The package bundles two third-party C libraries, 'miniz' (MIT, Rich
Geldreich, Tenacious Software LLC, and RAD Game Tools and Valve Software) and
'libdeflate' (MIT, Eric Biggers and Google LLC). Both are recorded in
Authors@R with role "cph", and the full licence texts are in inst/COPYRIGHTS.
There are no compiled-code dependencies outside the package.

The 'miniz' build on Windows emits two -Wunused-function warnings
(mz_freopen, mz_stat64). These come from the vendored upstream sources: the
functions are only referenced by the archive *writing* paths, which the package
compiles out via -DMINIZ_NO_ARCHIVE_WRITING_APIS.
