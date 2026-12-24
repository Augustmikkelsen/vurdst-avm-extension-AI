# Paper VII: A valuation an owner can check (outline)

**Status:** outline. No analysis yet.

## Question

How close can a valuation come to the best model if every step can be shown to
the owner on one page: named sales, visible adjustments, one result?

## What exists

- Boucher (2026, working paper) tests the comparable-sales method on 391,000
  sales in Quebec against hedonic and boosted models. A repeat on Danish data is
  not enough for a paper.
- Knebelmann, Pouliquen & Sarr (IFS WP 26/34) study the acceptance of
  algorithmic valuation in Dakar.

## Possible contribution

1. For given smoothing parameters, the prediction of an additive model is a
   weighted sum of past sales (on the working scale of the fit). Write each
   valuation that way and ask how many sales are needed to reproduce it.
2. Do the same for land values, where the two-step method of Paper II hides the
   link between a value and the sales behind it.
3. Test when a gap between the main model and a simple rule should trigger a
   manual review.

## Design

1. Benchmark: median price per square metre of the most similar sales, indexed
   to the valuation date, using only earlier sales.
2. The same with adjustments taken from the additive model.
3. Compare with Papers I and III on random folds and on spatially separated
   folds.
4. Measure the length of the explanation: number of sales and adjustments that
   bring the value within 1, 5 and 10% of the model's.

## Data

`data/model_dataset.rds`.

## Main risk

If the weights spread over thousands of sales, the exact rewriting explains
nothing, and only the approximation in step 2 is useful.
