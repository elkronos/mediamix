# Allocate a budget across channels

Splits a total budget across the channels of a plan so that the media
response the model predicts is as large as possible. Each channel's
whole series is rescaled, so its flighting is kept, and each channel's
total spend stays within its bounds.

## Usage

``` r
allocate_budget(
  plan,
  spec,
  coefficients,
  total = NULL,
  lower = NULL,
  upper = NULL,
  by = NULL,
  steps = 200L,
  extend = 0L
)
```

## Arguments

- plan:

  A data frame with one row per period and a numeric column of spend for
  each channel in `spec`. Spend must be complete, finite and
  non-negative. Other columns may be present.

- spec:

  A list with one entry per channel, named after the channel's column in
  `plan`. Each entry is a list with elements `adstock` and `saturation`,
  in the form
  [`media_transform()`](https://elkronos.github.io/mediamix/reference/media_transform.md)
  takes them, and optionally `order`. An element left out takes
  [`media_transform()`](https://elkronos.github.io/mediamix/reference/media_transform.md)'s
  default, so an entry without `adstock` gets geometric carryover at
  `decay = 0.5`; write `adstock = NULL` for none.

- coefficients:

  A numeric vector of the channels' fitted coefficients, named by
  channel, such as `coef(fit)`. Every channel in `spec` needs one; other
  names, such as the intercept and the controls, are ignored.

- total:

  Total spend to allocate across the channels in `spec`. Defaults to
  their total in `plan`, which asks how the current budget would best be
  split. It must lie between the sum of `lower` and the sum of `upper`.

- lower, upper:

  Bounds on each channel's total spend: a numeric vector named by
  channel, or one number for every channel. A channel not named gets `0`
  and `Inf`.

- by:

  Optional grouping, so that carryover runs within each group, such as a
  geography, and never from one into the next: column names of `plan`,
  or a vector or data frame of vectors with one element or row per row
  of `plan`, as for
  [`media_transform()`](https://elkronos.github.io/mediamix/reference/media_transform.md).

- steps:

  Number of equal increments that the budget above the lower bounds is
  divided into, at most 10,000. More steps give a finer answer and take
  longer: the number of transforms grows with `steps` times the number
  of channels, and the search with `steps` squared.

- extend:

  Number of zero-spend periods appended to the end of the series (to
  each group, when `by` is supplied) before response is summed, as for
  [`marginal_roi()`](https://elkronos.github.io/mediamix/reference/marginal_roi.md).
  The default `0` counts response only inside the plan's periods.

## Value

An `mm_allocation` object, a list with:

- `allocation`:

  A data frame with one row per channel in `spec`, in its order, and
  columns `channel`, `current_spend`, `recommended_spend`,
  `current_response`, `recommended_response` and `mroi`. Response is as
  [`simulate_plan()`](https://elkronos.github.io/mediamix/reference/simulate_plan.md)
  defines it. `mroi` is the marginal return at the recommended spend,
  computed as
  [`marginal_roi()`](https://elkronos.github.io/mediamix/reference/marginal_roi.md)
  does: the extra response from a 1% increase in that spend, per unit of
  the increase. It is `NA` where the recommended spend is zero.

- `plan`:

  The recommended plan: `plan` with each channel's column rescaled to
  its recommended total.

- `total`, `step`, `steps`:

  The budget allocated, the size of one increment and the number of
  increments.

It has a [`print()`](https://rdrr.io/r/base/print.html) method, which
names the channels whose budget changes by more than half (see *Set
bounds*), [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
and `tidy()` methods that return `allocation`, and a
[plot()](https://elkronos.github.io/mediamix/reference/plot.mm_allocation.md)
method.

## Details

Each channel's response is computed at its lower bound and at every
multiple of the step above it, up to its upper bound, by rescaling the
channel's whole series. Dynamic programming then picks the combination
of levels, one per channel, that spends `total` exactly with the largest
total response.

The result is the best allocation on that grid for curves of any shape,
S-shaped Hill curves (`shape > 1`) included. Such a curve returns little
on its first increments, so a search that hands out the budget one
increment at a time, each to the channel whose next increment returns
most, can leave the channel unfunded however well it pays further up.
Comparing every level of every channel avoids that. Nothing between grid
points is searched, so the answer is only as fine as the step; rerun
with a larger `steps` to check that it has settled. The one exception is
the current split: when it spends `total`, is within the bounds and
returns more than every grid point, it is the recommendation, so the
predicted response is never below that of an allowed current plan. Where
every curve is concave and no bound binds, the channels' `mroi` values
come out close to equal; a channel held at a bound can have a higher or
a lower one.

The whole of `total` is spent, since the question is how to split a
given budget. An `mroi` below 1 says the last part of a channel's budget
returns less than it costs, and a smaller `total` may then be better.

The answer is only as good as the fitted curves. A curve is identified
only over the spend levels the data contains, so a recommendation that
takes a channel far beyond the spend it has run at is extrapolation;
test a large move before making it (see
[`marginal_roi()`](https://elkronos.github.io/mediamix/reference/marginal_roi.md)).

A channel with no spend in `plan` has no flighting to rescale, so it
stays at zero, with a message, and a lower bound above zero for it is an
error. To consider it, give it small weights in the periods it should
run, for example `plan$video <- 1e-6` for an even spread.

## Set bounds

Coefficients are estimated with error, and an unbounded search tends to
move the most money towards channels whose coefficients are
overestimated. Without `lower` and `upper` a channel can go to zero or
to several times its current spend, so give both for any recommendation
you mean to act on.

In 80 simulated histories of 156 weeks built like `mm_weekly`, with the
true transforms and coefficients estimated by least squares (negative
ones set to zero), the unbounded split of the last 52 weeks returned
less in truth than the current one in 56% of histories, and changed the
media response by -1.4% on average. Holding each channel within 30% of
its current spend, it returned less in 7.5% of them and gained 1.3% on
average; within 50%, 15% and 1.2%. Those figures depend on the noise and
on how good the current split is: bounds also limit the gain available
when a budget is badly split.

[`print()`](https://rdrr.io/r/base/print.html) names each channel whose
recommended spend is more than 50% above or below its current spend, as
a prompt to check the bounds.

## Planning future periods

`plan` is transformed on its own, from a cold start: spend before its
first row is unknown to it, so a plan of only the coming quarter leaves
out the carryover already in flight and understates the response of slow
channels. Put the carryover in the spec, as `state` in each channel's
`adstock` list, computed by
[`adstock_state()`](https://elkronos.github.io/mediamix/reference/adstock_state.md)
from the spend up to the plan's first period. Set `extend` as well, so
that spend late in the plan is credited with the response that arrives
after it. The same `state` works in
[`simulate_plan()`](https://elkronos.github.io/mediamix/reference/simulate_plan.md).
It belongs to that one plan: leave it out of the spec used on the full
history. The last example shows the steps.

## See also

[`plot.mm_allocation()`](https://elkronos.github.io/mediamix/reference/plot.mm_allocation.md),
[`simulate_plan()`](https://elkronos.github.io/mediamix/reference/simulate_plan.md),
[`reallocate()`](https://elkronos.github.io/mediamix/reference/reallocate.md),
[`marginal_roi()`](https://elkronos.github.io/mediamix/reference/marginal_roi.md)

## Examples

``` r
data(mm_weekly)
north <- mm_weekly[mm_weekly$geo == "north", ]
truth <- attr(mm_weekly, "truth")
channels <- c("search", "social", "display")
spec <- lapply(stats::setNames(channels, channels), function(ch) list(
  adstock = list(decay = truth$decay[[ch]]),
  saturation = list(half_max = truth$half_max[[ch]],
                    shape = truth$shape[[ch]])
))

# The same budget, split to maximise the predicted response, with every
# channel kept within 30% of its current spend
now <- colSums(north[channels])
best <- allocate_budget(north, spec, truth$beta, lower = 0.7 * now,
                        upper = 1.3 * now, steps = 100)
best
#> 
#> ── Budget allocation 
#> A total of 138,213, in 100 increments of 414.639.
#> Predicted media response: 479,899 now, 486,486 recommended.
#>  channel current_spend recommended_spend current_response recommended_response
#>   search         74560             86192           325735               348584
#>   social         36716             33165           105770                99592
#>  display         26937             18856            48394                38310
#>   mroi
#>  1.810
#>  1.803
#>  1.402
#> The recommended plan is in $plan.
plot(best)


# Plan the last 13 weeks, starting from the carryover of the weeks before
past <- north[1:143, ]
quarter <- north[144:156, ]
spec_next <- spec
for (ch in channels) {
  spec_next[[ch]]$adstock$state <-
    adstock_state(past[[ch]], decay = spec[[ch]]$adstock$decay)
}
now <- colSums(quarter[channels])
allocate_budget(quarter, spec_next, truth$beta, lower = 0.7 * now,
                upper = 1.3 * now, steps = 100,
                extend = effective_window(max(truth$decay[channels]), 0.99))
#> 
#> ── Budget allocation 
#> A total of 12,484, in 100 increments of 37.452.
#> Predicted media response: 44,165.6 now, 44,870.8 recommended.
#>  channel current_spend recommended_spend current_response recommended_response
#>   search          6270              7348            27987                30147
#>   social          3442              3196            10791                10346
#>  display          2772              1940             5387                 4378
#>   mroi
#>  1.840
#>  1.853
#>  1.356
#> The recommended plan is in $plan.
```
