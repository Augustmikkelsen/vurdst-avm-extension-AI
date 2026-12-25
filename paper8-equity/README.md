# Paper VIII: Who pays the land tax? (outline)

**Status:** outline. No analysis yet.

**Scope:** our own models on the published dataset. Nothing here describes or
assesses the official valuations.

## Question

Are cheap and expensive lots valued at the same share of their price once noise
in the prices is removed? Can unequal treatment be told apart from imprecision?

## What exists

- Land assessments against modelled values: Lin & Jhen (2009), Taipei; Bell &
  Bowman (2008), three US areas.
- Noise in prices creates apparent regressivity: Kochin & Parks (1982), Clapp
  (1990), McMillen & Singh (2022), Amornsiripanitch (2022).
- Land assessments against lot sales are routine in US ratio studies, for example
  Idaho's for 2024 values (published June 2025). The comparison itself is not new.
- Outside the US: Bertot (SSRN 7747540, 2026; abstract read) compares official land
  values with lot prices in New South Wales.
- What we have not found (December 2026) is a study that removes the noise in lot
  prices and shows who pays the tax.

## Design

1. Out-of-fold land values from the models of Paper II, with and without house
   prices.
2. Standard measures (PRD, PRB, slope of the ratio on price) next to measures
   that allow for noise: the lot's other sale as instrument, the noise estimate
   of Paper III, and distribution-based measures.
3. Results on random and on spatially separated folds, by municipality type.
4. Compare with calibration: a model can be right on average at every value it
   gives and still look regressive when lots are sorted by price, because it
   misses information.
5. Translate the differences into tax under the current rates.

## Data

`data/model_dataset.rds`. About 430 lots were sold exactly twice. The
results cannot say anything about the actual tax.

## Main risk

Lots that are resold are unusual, and both sales may share the same unobserved
feature. The results describe our own models only.
