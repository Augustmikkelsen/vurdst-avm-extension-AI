# Paper VII: A valuation an owner can check (outline)

**Status:** outline. No analysis yet.

**Scope:** our own models on the published dataset. Nothing here describes or
assesses the official valuations.

## Question

How close can a valuation come to the best model if every step can be shown to
the owner on one page: named sales, visible adjustments, one result?

## What exists

- Boucher (2026, working paper) tests the comparable-sales method on 391,000
  sales in Quebec against hedonic and boosted models. A repeat on Danish data is
  not enough for a paper.
- Sijp (2026) finds that an additive model matches the assessor's boosted trees in
  Cook County (read in part only). The paper must say what it adds to that.
- The British Valuation Office Agency has built a transparent regression for Welsh
  homes, corrected with the residuals of the five most similar sales, for a
  revaluation planned for 2028. Such a correction is thus not new for houses, and
  land is the open part.
- Poursabzi-Sangdeh et al. (2021) find that people who see how a model works can be
  worse at correcting its large errors. Being able to follow a value is not the
  same as being able to correct it.
- Knebelmann, Pouliquen & Sarr (IFS WP 26/34) study the acceptance of
  algorithmic valuation in Dakar.

## Possible contribution

1. Test whether a short list of nearby sales, each adjusted with the terms of an
   additive model, can match the additive model itself, and how far both are from
   the best flexible model.
2. Do the same for land values, where the two-step method of Paper II hides the
   link between a value and the sales behind it.
3. Test when a gap between the main model and a simple rule should trigger a
   manual review.

## Design

1. Benchmark: median price per square metre of the most similar sales, indexed
   to the valuation date, using only earlier sales.
2. The nearest sales, each adjusted for size, age and date with the additive
   model, and averaged by distance. Leave out the home's own earlier sales.
3. Compare with Papers I and III forward in time, on random folds and on
   spatially separated folds.
   Give the flexible model the same variables as well as more, so that the cost
   of a simple form is not mixed up with missing information.
4. A second form: the value from Paper I's model plus one visible correction, the
   average error of the model on the nearest sales. Shrink the correction towards
   zero when it rests on few sales.
5. Vary the length of the explanation: the number of sales and of adjustments.

## Data

`data/model_dataset.rds`.

## Main risk

Nearby sales explain a value only where there are some. In thin areas the short
list may be less accurate than the model, and the paper must say where.
