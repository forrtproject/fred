# Assessing replication success

``` r

library(FReD)
library(dplyr)
library(ggplot2)
```

## Different criteria for replication success

Whether a replication is successful can be assessed in many different
ways that answer different questions. Many criteria have been proposed,
and some of them have been implemented in
[`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md) -
we will briefly introduce them here, and then compare their results.

Each criterion answers a different question, so the same replication can
count as a success under one and a failure under another. None of them
says why a replication failed, and none shows on its own whether the
original finding holds. Use them alongside the studies themselves.

### Repeated significance

Potentially the most basic question is whether a replication again
yields a statistically significant result in the same direction as the
original finding. This has been used to generate many of the previous
headline findings about replicability, and is easily interpretable.
However, there are some limitations:

- It ignores the evidence provided by the original study entirely, and
  might thus assume that a difference in significance is statistically
  significant.
- It does not consider the size of the effect, so that large-scale
  replications that find tiny effects may still be considered
  successful.
- It does not consider the quality of the replication, so that a
  replication with a tiny sample size may be reported as a failed
  replication, while it does not tell us anything about the original
  effect.

To use this criterion, set `criterion = "significance_r"` in
[`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md).

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .1, n_r = 1000,
                           criterion = "significance_r")
#>   outcome                  outcome_detailed outcome_report
#> 1 success replication effect is significant        success
```

### Aggregated Significance

Another approach is to aggregate the effect sizes from the original and
replication studies using a meta-analytic approach and assess whether
their combined effect is significantly different from zero. This method
considers the evidence from both studies together, offering a more
integrated perspective.

However, it assumes that the quality of evidence from both studies is
comparable - which may not be the case if the original study is likely
to have been subject to selective reporting (i.e., publication bias) or
other questionable research practices. In that case, the reported effect
sizes are likely inflated, so that more trust should be placed in the
replication study.

To use this criterion, set `criterion = "significance_agg"` in
[`assess_replication_outcome()`](https://forrt.org/fred/reference/assess_replication_outcome.md):

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .1, n_r = 50,
                           criterion = "significance_agg")
#>   outcome
#> 1 success
#>                                                                outcome_detailed
#> 1 aggregated effect is significantly different from 0 and in the same direction
#>   outcome_report
#> 1        success
```

### Consistency with Replication Confidence Interval

This criterion checks whether the original effect size falls within the
confidence interval of the replication effect size. If it does, it
suggests that the replication is consistent with the original finding,
taking into account the uncertainty of the replication study.

This method is beneficial because it directly compares the two studies,
emphasizing whether the original result is plausible given the
replication data. However, it makes lower-powered replications more
likely to be considered “successful”, even if their point estimate is
far from the original effect size. Conversely, it makes large (and thus
more precise) replications more likely to be considered “failed”, even
if their point estimate is close to the original effect size.

To use this criterion, set `criterion = "consistency_ci"`.

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .3, n_r = 50,
                           criterion = "consistency_ci")
#>   outcome                                outcome_detailed outcome_report
#> 1 success Original effect size is within replication's CI        success
assess_replication_outcome(es_o = .5, n_o = 50, es_r = .4, n_r = 500,
                           criterion = "consistency_ci")
#>   outcome                                    outcome_detailed outcome_report
#> 1 failure Original effect size is not within replication's CI        failure
```

### Prediction Intervals

Prediction intervals offer another way to assess consistency by checking
whether the replication effect size falls within the prediction interval
derived from the original study. This interval accounts for the expected
variability in replication results and provides a broader test than
confidence intervals.

This method is beneficial because it considers the uncertainty in both
the original and replication studies. However, particularly for small
replication studies, the prediction interval may be very wide, making it
very difficult to reject them through replications.

To use this criterion, set `criterion = "consistency_pi"`

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .3, n_r = 500,
                           criterion = "consistency_pi")
#>   outcome                                          outcome_detailed
#> 1 success Replication effect size is within the prediction interval
#>   outcome_report
#> 1        success
```

### Homogeneity of Effects

This criterion tests whether the effects from the original and
replication studies are statistically different from each other, using a
heterogeneity test (i.e., a Q-test). This is the most rigorous test for
the question whether a replication contradicts an original study (if the
original study’s claim is taken to encompass its full statistical
uncertainty).

However, this test generally has low power, making replication failures
for *small* original studies rather unlikely. Also, note that effect
sizes can be homogeneous even if the joint effect is not significant, so
that a replication might be considered successful even if the aggregate
evidence does not support the existence of an effect.

To use this criterion, set `criterion = "homogeneity"`:

``` r

assess_replication_outcome(es_o = .2, n_o = 100, es_r = 0, n_r = 500,
                           criterion = "homogeneity")
#>   outcome              outcome_detailed outcome_report
#> 1 success effects are not heterogeneous        success
```

### Homogeneity and Significance

This criterion combines the assessment of homogeneity with the
significance of the effect sizes. It considers a replication as
successful if the effect is not statistically different from the
original study and the combined effect is significantly different from
zero. This method provides a balanced assessment that considers both
consistency and evidence strength - yet still has low power to identify
replication failures driven by an exaggeration of the reported effect
size in small studies.

To use this criterion, set `criterion = "homogeneity_significance"`:

``` r

assess_replication_outcome(es_o = .2, n_o = 100, es_r = 0, n_r = 500,
                           criterion = "homogeneity_significance")
#>   outcome                                 outcome_detailed
#> 1 failure effect sizes are homogeneous but not significant
#>                              outcome_report
#> 1 failure (homogeneous but not significant)
```

### Small Telescopes

Derived from Simonsohn (2015), the small telescopes approach tests
whether the replication effect size is larger than the effect size that
would have given the original study a power of 33%. This criterion is
based on the idea that a successful replication should indicate that the
original study provided some evidence (rather than being a lucky guess).
However, this can label replications with substantial effect sizes as
failures if the original study was very small, so it is not an
appropriate criterion if the focus is on the truth of claims, rather
than the quality of evidence.

To use this criterion, set `criterion = "small_telescopes"`:

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .2, n_r = 100,
                           criterion = "small_telescopes")
#>   outcome                                             outcome_detailed
#> 1 success original study had >= 33% power to detect replication effect
#>   outcome_report
#> 1        success

assess_replication_outcome(es_o = .5, n_o = 30, es_r = .2, n_r = 100,
                           criterion = "small_telescopes")
#>   outcome                                            outcome_detailed
#> 1 failure original study had < 33% power to detect replication effect
#>   outcome_report
#> 1        failure
```

### Reported success

The criteria above calculate an outcome from effect sizes and sample
sizes. Reported success instead uses the replication authors’ own
description of their result, as coded in the `reported_success` variable
of FReD. Its labels are returned as coded: *successful*, *statistically
successful but flawed*, *failed*, *mixed*, *uninformative* and
*descriptive only*.

This shows how a replication was understood by the people who ran it,
and it is available for replications without usable effect sizes.
However, authors may apply different standards, so the same statistical
result can be described differently in two reports.

To use this criterion, set `criterion = "reported_success"` and pass the
coded outcomes as `reported_success`. Where no outcome is coded, the
function falls back on `result` if it is provided, and otherwise returns
“Not calculable”.

``` r

assess_replication_outcome(es_o = .5, n_o = 50, es_r = .1, n_r = 1000,
                           criterion = "reported_success",
                           reported_success = "mixed")
#>   outcome outcome_detailed outcome_report
#> 1   mixed            mixed          mixed
```

## Comparing different criteria for replication success

To compare the different criteria, we plot the aggregate outcomes based
on the FReD dataset. For this, we ignore studies that have not been
coded. All criteria are compared on the same replications, namely those
with effect sizes for both studies, so the reported success bar leaves
out replications that have a reported outcome but no usable effect
sizes. For reported success, the percentage shows replications reported
as *successful*, and the other labels are shown separately.

``` r

df <- load_fred_data() %>%
  filter(!is.na(es_r) & !is.na(es_o))

criteria <- tribble(
  ~criterion,                  ~name,
   "significance_r",            "Significance\n(replication)",
   "significance_agg",          "Significance\n(aggregated)",
   "consistency_ci",            "Consistency\n(confidence interval)",
   "consistency_pi",            "Consistency\n(prediction interval)",
   "homogeneity",               "Homogeneity",
   "homogeneity_significance",  "Homogeneity +\nSignificance",
   "small_telescopes",          "Small Telescopes",
   "reported_success",          "Reported Success"
)

decisions <- lapply(criteria$criterion, function(criterion) {
  df %>%
    mutate(assess_replication_outcome(es_o, n_o, es_r, n_r, criterion = criterion,
                                      reported_success = reported_success, result = result)) %>%
    mutate(outcome = case_when(outcome == "successful" ~ "success",
                               outcome == "failed" ~ "failure",
                               .default = outcome)) %>%
    select(outcome, outcome_detailed)
})

names(decisions) <- criteria$criterion

results <- decisions %>%
  bind_rows(.id = "criterion") %>%
  count(criterion, outcome, outcome_detailed) %>%
  left_join(criteria, by = "criterion") %>%
  arrange(outcome != "success", -n) %>%
  mutate(criterion = factor(name, levels = unique(name)))

success_shares <- results %>% 
  bind_rows() %>%
  group_by(criterion) %>% 
  summarise(success_share = sum(n[!is.na(outcome) & outcome == "success"]) / sum(n),
            success_count = sum(n[!is.na(outcome) & outcome == "success"])) %>% 
  mutate(outcome = "success")

p <- results %>%
  ggplot(aes(criterion, n, fill = outcome, text = outcome_detailed)) +
  geom_col(position = "stack", color = "black") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  geom_text(aes(label = paste(round(success_share*100, 1), "%"), text = NULL, y = success_count/2), data = success_shares) +
  labs(y = "k", x = "Success criterion") +
    scale_fill_manual(values = c(
    "success" = "#66C2A5",        
    "failure" = "#FC8D62",        
    "OS not significant" = "#BFBFBF", 
    "statistically successful but flawed" = "#D88201",
    "mixed" = "#FFD700",
    "uninformative" = "#D3D3D3",
    "descriptive only" = "#B0C4DE",
    "NA" = "#808080"              
  ))


p %>% 
  plotly::ggplotly(tooltip = c("text", "n"))
```

### Which criteria count more replications as successes?

Two criteria could give the same success rate yet count entirely
different replications as successes. Here we compare their decisions on
each row of FReD. **Agreement** means both criteria indicate success or
both indicate failure.

We include a row only when both criteria give one of these two answers.
For example, repeated significance gives no such answer when the
original result was non-significant. For reported success, we include
only *successful* and *failed*. The number of rows can therefore differ
across pairs.

``` r

# Each vector follows the original row order, even where study IDs repeat.
binary <- lapply(decisions, function(x) {
  factor(x$outcome, levels = c("success", "failure"))
})

# table() drops a row if either decision is missing or outside these levels.
compare <- function(a, b) table(binary[[a]], binary[[b]])
example_pair <- compare("significance_r", "consistency_ci")
example_pair
#>          
#>           success failure
#>   success     188     226
#>   failure      72     410
```

The rows show repeated significance and the columns show consistency
with the replication confidence interval (CI). The criteria agree on 598
of 896 rows. Repeated significance alone indicates success in 226 rows,
while CI consistency alone indicates success in 72. The difference in
success rates is therefore 17.2 percentage points.

In the matrix, the **top** of each cell shows how often only the
criterion above it indicates success. The **right** shows how often only
the criterion to its right does. Darker blue indicates a larger share.
The larger of the two is in bold. The grey corner shows agreement.
Percentages may not sum to 100% due to rounding.

**Select a pair** to see the original and replication effects behind
these decisions. To compare one criterion with all seven others, choose
it from the menu. PI stands for prediction interval.

**Why might these criteria disagree?** Consider repeated significance
and CI consistency again. A precise replication can detect an effect in
the original direction while ruling out an effect as large as the
original estimate. Conversely, a wide confidence interval can include
both zero and the original estimate. For the rows where only repeated
significance indicates success, the median replication sample size is
587.5. For the rows where only CI consistency indicates success, it is
50.
