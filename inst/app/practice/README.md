# Practice examples

One YAML file per example. The app lists them in file-name order, in two
groups:

* `check-*.yml` (`type: check`): a paper, fictional unless `source` cites a publication (then the numbers are the publication's own and have a verification script). Students type the
  numbers in `as_printed` into Check Paper. `check` is the answer key: the
  test (`check$test`, an id in `inst/app/text/tests.yml`), the numbers
  (`check$reported`), test arguments such as `mu` (`check$args`) and what the
  paper says it did (`check$claims`). `expected` records what reprokit
  should say (`checked`, `consistent`); a test holds the file to it.
* A published example has no `scenario_reason` and shows no reason box.
  Name it `check-00-*` to list it first.
* `share-*.yml` (`type: share`): a fictional dataset in `data/`, made by
  `data-raw/make-practice-data.R` in the package root. There is exactly one per
  test in the Check Paper menu, numbered `share-01` to `share-12` in menu order. It is
  offered in Publish data under "Practice dataset"; picking it selects the analysis in
  `analysis` (`test`, `version`, `columns`, and `mu` where the test has one). Step 3 stays empty: the reason box is
  the student's own. `expected_verdict` must be the verdict of
  `reprokit::sufficient_stats()`; a test checks it.
* Sizes: every group or cell has at least 20 rows (goodness of fit: at least 25 per
  category), the total at least 60 (paired: 40 pairs), so the data pass the disclosure
  check at a threshold of 10. `answer` is under 70 words and, when the verdict is not
  `apa_suffices`, does not blame a small sample.

Rules:

* Quote every reported number (`"2.85"`), so its decimals are kept. A bare
  `n:` key is fine: the loader keeps `n` and `y` as names instead of reading
  them as yes/no. A table of counts or cell values is a list of rows.
* `share-*.yml` cards show `plan` under `reason_label` when the authors do
  share their data. `scenario_reason` is the authors' reason in the story; it is
  shown on the card and never typed into the app for the student.
* The cards never say which kind of example they are. Keep the verdict and
  the lesson in `answer`, which stays folded until a student opens it.
* No emoji: a test checks every file.
* Real examples must be verified at source resolution first (project plan,
  section 8).
