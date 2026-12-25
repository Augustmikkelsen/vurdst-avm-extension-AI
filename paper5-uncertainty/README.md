# Paper V: The price of caution (outline)

**Status:** outline. No analysis yet.

**Scope:** our own models on the published dataset. Nothing here describes or
assesses the official valuations.

## Question

How sure is a modelled valuation, and how do uniform and varying safety margins
compare in a property tax?

## Why it matters

Tax systems often allow for error in valuations with one margin for every home,
while the accuracy of a model can vary between homes and areas. Which rule is
preferable is a trade-off, not something the data can settle alone.

## What exists

- Prediction intervals for home valuations: Bastos & Paquette (2025); Hjort,
  Hermansen, Pensar & Williams (arXiv 2312.06531).
- Values set at a lower percentile of each home's own error distribution:
  Steinbakk & Aldrin (2012), Norwegian holiday homes. The closest precedent.
- That a value should be lowered more when it is less certain is a textbook result:
  Varian (1975), Cain & Janssen (1995).
- What a government gives up to avoid overcharging: Anagol et al. (2025), Mumbai.
- No comparison of deduction rules at equal revenue in a tax base found (search
  of December 2026).

## Design

1. Out-of-fold predictions with all sales of a property in the same fold.
2. Conformal intervals: one national width, widths by municipality type, and
   widths that vary by home. Check coverage by region, predicted value and
   distance to other sales.
3. The same for lot sales, using the land models of Paper II.
4. Test whether the margin itself can be explained: a rule based on a few visible
   facts, such as the model's errors on nearby sales, against a flexible model.
5. Estimate how much tax base each rule gives up for each krone of
   overvaluation it removes.
6. Compare deduction rules that raise the same revenue: a uniform deduction and
   one that follows the uncertainty. Report who is protected, who pays, and how
   far equal homes drift apart.
7. Separate noise in the sale price from errors in the valuation with the noise
   estimate of Paper III.

## Data

`data/model_dataset.rds`. Lot sales in the capital are few.

Repeat the main test for apartments and summer houses (Paper IV), whose sales are
in the unfiltered files of the Zenodo record. A rule that suits houses need not
suit them.

## Main risk

A home valued above its price may simply have sold cheaply. Step 7 decides
whether the results can be interpreted.

## Depends on

Paper III (noise in prices), Paper II (land models).
