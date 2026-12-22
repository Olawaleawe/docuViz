## Submission

This is a new submission.

## Notes for the reviewers

* Words that a spell checker may flag in DESCRIPTION are proper names (Mihalcea,
  Tarau, Seung) or British spelling (Visualisation; Language: en-GB).
* No function writes to the user's file space by default. `doc_report()` and
  `doc_auto()` write below `tempdir()` unless the user names a path.
* The examples of `doc_report()` and `doc_auto()` are in `\donttest{}` because
  they render many plots and take more than five seconds.
* Internet access happens only when the user passes a web address to
  `doc_read()`, and it fails with an informative error.
