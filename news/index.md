# Changelog

## FReD (development version)

### Data source

- The Explorer now shows the Zenodo release date separately from its own
  update date.
- FReD now downloads its data from the FReD release on Zenodo
  (<https://doi.org/10.5281/zenodo.24461606>) instead of OSF. The latest
  version is resolved through the Zenodo API when the data is first
  downloaded, and the package reads its `fred.csv` file. `FRED_DATA_URL`
  and `FRED_DATA_FILE` still override the default and accept .csv or
  .xlsx files.
- Online,
  [`create_citation()`](https://forrt.org/fred/reference/create_citation.md)
  and the codebook follow versioned Zenodo API and record-page file
  links in `FRED_DATA_URL`. Other URLs and local paths alone do not
  identify a release, so the package uses the latest FReD metadata.
  Offline, it uses the bundled snapshot.
- [`get_dataset_changelog()`](https://forrt.org/fred/reference/get_dataset_changelog.md)
  reads the cumulative changelog from the latest Zenodo release,
  including earlier OSF releases.
- [`load_variable_descriptions()`](https://forrt.org/fred/reference/load_variable_descriptions.md)
  (the Variables tab in the Explorer) reads the variable descriptions
  from the Zenodo codebook (`fred_codebook.csv`), plus the effect sizes
  and outcome that the package derives (`es_o`, `es_r`, `result`). They
  replace the 12 inbuilt descriptions, which used variable names from
  before version 0.2.0.

### Changes to meta-analysis

- Aggregated significance and the two homogeneity criteria now pool
  Fisher-transformed correlations with weights of `n - 3`. Results may
  differ from earlier versions, and pairs with either sample size at
  most three are no longer classified. Sampling variances for converted
  correlations are approximate.
- Explorer moderator models now weight replication effects by
  replication sample size. Numeric slopes and their tests use the same
  model with an intercept. Slopes are on the Fisher z scale, while group
  means and their confidence limits are reported as correlations.

### New features

- [`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md)
  accepts `alpha` for sensitivity analyses. The default remains 0.05. A
  lower threshold makes significance harder to establish but widens
  intervals and makes heterogeneity harder to detect. Reported Success
  is unaffected.
- Added **Reported Success** as a success criterion in
  [`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md)
  (`criterion = "reported_success"`) and the FReD Explorer. It uses the
  outcome reported by the replication authors, as coded in the
  `reported_success` variable, and matches the criterion of the same
  name in the web-based Explorer. The default criterion is unchanged.
- [`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md)
  can now optionally evaluate coded p-values from the dataset (with
  fallback to `p_from_r()`) for `"significance_r"` and
  `"homogeneity_significance"`; see
  [`?assess_replication_outcome`](https://forrt.org/fred/reference/assess_replication_outcome.md)
  for details
  ([5e631e5](https://github.com/forrtproject/FReD/commit/5e631e5)).

### Bug fixes

- Fixed offline snapshot and
  [`read_fred()`](https://forrt.org/fred/reference/read_fred.md) type
  coercion so `pval_value_o`/`pval_value_r` are numeric and
  `es_value_o`/`es_value_r` stay character by default, recovering ~1,220
  APA test-statistic strings previously lost as `NA`
  ([5e631e5](https://github.com/forrtproject/FReD/commit/5e631e5),
  [1e8c225](https://github.com/forrtproject/FReD/commit/1e8c225)).
- Fixed replication outcome bugs in
  [`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md)
  and
  [`code_replication_outcomes()`](https://forrt.org/fred/reference/code_replication_outcomes.md)
  (reversal detection in `significance_agg`, unreachable
  `"inconsistent, opposite"` labels, `QEp` boundary and missing-data
  handling in `homogeneity_significance`, and `NA` p-value
  classification)
  ([5e631e5](https://github.com/forrtproject/FReD/commit/5e631e5),
  [1e8c225](https://github.com/forrtproject/FReD/commit/1e8c225)).
- [`add_replication_power()`](https://forrt.org/fred/reference/add_replication_power.md)
  now returns `NA` when `n_r <= 2` (`df <= 0`, where a correlation test
  cannot be run) and floors power at `alpha` (default `0.05`) when
  `2 < n_r < 4` with a valid `es_o`, instead of returning `0` for
  `n_r < 4`.
- Fixed effect-size parsing and helper edge cases:
  [`align_effect_direction()`](https://forrt.org/fred/reference/align_effect_direction.md)
  preserves `es_r` when `es_o` is `0` or `NA`;
  [`convert_effect_sizes()`](https://forrt.org/fred/reference/convert_effect_sizes.md)
  supports decimal `df`, leading decimals, and `r-squared`/`f-square`
  aliases; `p_from_r()` and interval/power helpers guard invalid `n` and
  `|r| >= 1`
  ([5e631e5](https://github.com/forrtproject/FReD/commit/5e631e5),
  [1e8c225](https://github.com/forrtproject/FReD/commit/1e8c225)).
- Fixed FReD Explorer filtering/plotting edge cases and prevented
  [`update_offline_data()`](https://forrt.org/fred/reference/update_offline_data.md)
  from silently saving stale snapshots on read errors
  ([5e631e5](https://github.com/forrtproject/FReD/commit/5e631e5),
  [1e8c225](https://github.com/forrtproject/FReD/commit/1e8c225)).
- Chi-squared statistics are only converted to r when they can come from
  a 2 x 2 contingency table: chi2(1) with N and chi2 / N \<= 1. Other
  chi-squared values (df \> 1, no N, chi2 / N \> 1) return `NA` with a
  reason instead of impossible values such as r = 1.19
  (forrtproject/fred-data#66).
- [`add_common_effect_sizes()`](https://forrt.org/fred/reference/add_common_effect_sizes.md)
  honours dataset flags (`es_not_convertible_o`, `es_not_convertible_r`)
  for chi2(1) from Wald, likelihood-ratio, model-fit or goodness-of-fit
  tests, and records reasons in `es_o_na_reason` / `es_r_na_reason`.

## FReD 0.2.0

### Breaking Changes

- **New data source URL**: The package now uses a new data source with
  updated variable naming conventions
- **Variable naming convention**: All variable names now use `_o` suffix
  for original study variables and `_r` suffix for replication study
  variables (e.g., `es_original` → `es_o`, `n_replication` → `n_r`,
  `ref_original` → `ref_o`, `doi_replication` → `doi_r`)
- **[`run_annotator()`](https://forrt.org/fred/reference/run_annotator.md)
  deprecated**: The local annotator app has been removed.
  [`run_annotator()`](https://forrt.org/fred/reference/run_annotator.md)
  now opens the web version at forrt.org instead

### Notes

- If you have code that references old variable names, you will need to
  update it to use the new `_o`/`_r` suffixes

## FReD 0.1.0

### New features

- The Replication Database has merged with the FORRT Reversals &
  Replications project to become FReD
- The FReD R package now wraps the shiny apps, to facilitate
  installation and maintenance
- The Shiny apps now offer the choice between many methods to assess
  replication success, detailled in a vignette

### Enhancements

- Further expansion of the dataset
- The package now defaults to using offline data to speed up the apps,
  but prompts users to update data on package load after 30 days if a
  new release is available. To always use the latest data, run
  `use_FReD_offline(FALSE)`.

### Bug Fixes

- Change user defaults from options to environment variables, so that
  they are respected in background apps.
- Effect size conversions now retain the sign of the original effect
  size (and introduce it for odds ratios)
