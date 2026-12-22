## Submission

This is a new submission.

## Test environments

* Ubuntu 24.04, R 4.5.3
* Windows (win-builder), R 4.6.2 and R-devel

## Notes for the reviewers

* Words that a spell checker may flag in DESCRIPTION are proper names (Mihalcea,
  Tarau, Seung) or British spelling (Visualisation; Language: en-GB).
* No function writes to the user's file space by default. `doc_report()` and
  `doc_auto()` write below `tempdir()` unless the user names a path.
* The examples of `doc_report()` and `doc_auto()` are in `\donttest{}` because
  they render many plots and take more than five seconds.
* Internet access happens only when the user passes a web address to
  `doc_read()`, and it fails with an informative error.
