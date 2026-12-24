# Paper VIII: Who pays the land tax? (outline)

**Status:** outline. No analysis yet.

## Question

Are cheap and expensive lots valued at the same share of their price once noise
in the prices is removed? Does information from house prices make land values
more even?

## What exists

- Land assessments: Lin & Jhen (2009) and Lin (2010), Taipei; Bell & Bowman
  (2008), three US areas, against modelled values.
- Noise in prices creates apparent regressivity: Kochin & Parks (1982), Clapp
  (1990), McMillen & Singh (2022), Amornsiripanitch (2022).
- No study found of a national land tax base tested against lot sales with the
  noise removed (search of December 2026).

## Design

1. Out-of-fold land values from the models of Paper II, with and without house
   prices.
2. Standard measures (PRD, PRB, slope of the ratio on price) next to measures
   that allow for noise: the lot's other sale as instrument, the noise estimate
   of Paper III, and distribution-based measures.
3. Results on random and on spatially separated folds, by municipality type.
4. Translate the differences into tax under the current rates.

## Data

`data/model_dataset.rds`. About 430 lots were sold exactly twice. Official
assessments would be needed to say anything about the actual system.

## Main risk

Lots that are resold are unusual, and both sales may share the same unobserved
feature. The results describe our own models only.
