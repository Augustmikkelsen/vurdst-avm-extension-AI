# Paper VI: Fresh, indexed or averaged? (outline)

**Status:** outline, plus a first script. `averaging.R` runs step 3 of the design
for houses with a simplified version of Paper I's model:

```bash
Rscript paper6-revaluation/averaging.R            # about 4 minutes on 4 cores
Rscript paper6-revaluation/averaging.R Capital    # one municipality type
```

Results go to `output/paper6/` and are not tracked.

**Scope:** our own models on the published dataset. Nothing here describes or
assesses the official valuations.

## Question

When a home gets a new value relative to its neighbours, how much is the market
and how much is that the model was fitted to other sales? Is a new valuation
better than an indexed old one, or than an average of the two?

## Why it matters

Refitting a model moves homes relative to each other, partly because of which
sales happened to be in the data. How large that part is, and what dampening it
would cost in accuracy, is an open question for any mass appraisal.

## What exists

- How often to revalue: Kim & Hou (2025), Virginia and New York.
- Counterpoint: Berry & Wang (2024 draft) argue that more frequent valuation may
  not make assessments fairer. Adam, Hodge, Phillips & Xu (IFS R169, 2020)
  recommend local indexing between valuations.
- How much values jump when house models are refitted each quarter: Mayer,
  Bourassa, Hoesli & Scognamiglio (2019), Switzerland. The closest study found.
  Their measure mixes market change with change in the model.
- How stable individual predictions are: Riley & Collins (2023), in medicine.
- Stability of updated pricing models in insurance: Côté & Côté
  (arXiv 2611.17308).
- Averaging land values over years is existing tax practice in Vancouver, New South
  Wales, Queensland and Canberra. The theory goes back to Quan & Quigley (1991)
  and Lang & Nakamura (1991).
- Weighting valuations by their uncertainty gives the lowest error for Norwegian
  flats: Doerner, Oust & Pollestad (2026, abstract read). They combine valuations
  of the same home, not rounds.
- No split of valuation changes into market and estimation noise found, and no
  test on later sales of averaging rounds (search of December 2026).

## Design

1. Fit the house and land models to separate periods, and to random halves of
   the same period. The difference between halves measures the noise. All
   changes are relative to the municipality.
2. Split the noise in land values into the part from the lot sales and the part
   from the house prices behind the curve.
3. Compare four rules on later sales that no model has seen: old value indexed,
   new value, average of old and new, one model on both periods. Report accuracy
   and how many homes move.
4. Vary the weight on the new value and the index (national, regional, municipal) and the time between rounds.
5. Repeat with at least three model types, because the noise share depends on
   the model.

Resampling with replacement should be avoided in step 1: duplicated sales make
the smooth terms too flexible and overstate the noise. Use disjoint halves.

## Data

`data/model_dataset.rds`. Sales after 2023 would allow a longer test.

Repeat the main test for apartments and summer houses (Paper IV), whose sales are
in the unfiltered files of the Zenodo record. A rule that suits houses need not
suit them.

## Main risk

Dampening changes also slows the correction of true errors. The paper must show
both sides. It says nothing about why any official valuation changed.
