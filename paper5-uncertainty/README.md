# Paper V: The price of caution (outline)

**Status:** outline. No analysis yet.

## Question

How sure is each valuation, and do uniform safety margins protect all owners
equally?

## Why it matters

The Danish tax base is 80% of the assessed value, and an appeal changes a value
only if the change exceeds 20%. Both rules are the same for every home. The
accuracy of a model is not: Paper I finds large differences between the capital
and rural areas.

## What exists

- Prediction intervals for home valuations: Bastos & Paquette (2025); Hjort,
  Hermansen, Pensar & Williams (arXiv 2312.06531).
- No study found that uses such intervals to design the caution in a tax base
  (search of December 2026).

## Design

1. Out-of-fold predictions with all sales of a property in the same fold.
2. Conformal intervals: one national width, widths by municipality type, and
   widths that vary by home. Check coverage by region, predicted value and
   distance to other sales.
3. The same for lot sales, using the land models of Paper II.
4. Compare deduction rules that raise the same revenue: a uniform deduction and
   one that follows the uncertainty. Report who is protected, who pays, and how
   far equal homes drift apart.
5. Separate noise in the sale price from errors in the valuation with the noise
   estimate of Paper III.

## Data

`data/model_dataset.rds`. Lot sales in the capital are few.

## Main risk

A home valued above its price may simply have sold cheaply. Step 5 decides
whether the results can be interpreted.

## Depends on

Paper III (noise in prices), Paper II (land models).
