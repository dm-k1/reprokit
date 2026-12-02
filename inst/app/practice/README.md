# Practice examples

One YAML file per example. The app lists them in file-name order, in two
groups:

* `check-*.yml` (`type: check`): a fictional paper. Students type the
  numbers in `as_printed` into Check Paper. `check` is the answer key: the
  test (`check$test`, an id in `app/text/tests.yml`), the numbers
  (`check$reported`), test arguments such as `mu` (`check$args`) and what the
  paper says it did (`check$claims`). `expected` records what reprokit
  should say (`checked`, `consistent`); a test holds the file to it.
* `share-*.yml` (`type: share`): a fictional dataset in `data/`, made by
  `tools/make-practice-data.R`. It is offered in Publish data under
  "Practice dataset"; picking it selects the analysis in `analysis` (`test`,
  `version`, `columns`) and types `sharing_reason` into step 3.
  `expected_verdict` must be the verdict of `reprokit::sufficient_stats()`;
  a test checks it.

Rules:

* Quote every reported number (`"2.85"`), so its decimals are kept. A bare
  `n:` key is fine: the loader keeps `n` and `y` as names instead of reading
  them as yes/no. A table of counts or cell values is a list of rows.
* `share-*.yml` cards show `plan` under `reason_label` when the authors do
  share their data; `sharing_reason` is what gets typed into step 3 when the
  dataset is picked.
* The cards never say which kind of example they are. Keep the verdict and
  the lesson in `answer`, which stays folded until a student opens it.
* No emoji: a test checks every file.
* Real examples must be verified at source resolution first (project plan,
  section 8).
