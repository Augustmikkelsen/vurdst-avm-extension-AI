# Paper IX: Buying a house for the land (outline)

**Status:** outline. No analysis yet.

**Scope:** our own models on the published dataset. Nothing here describes or
assesses the official valuations.

## Question

What is land worth where almost no empty land is sold, and is a building worth
the same everywhere?

## What exists

- Demolition sales as evidence of land value: Rosenthal & Helsley (1994), Dye &
  McMillen (2007), Gedal & Ellen (2018); Barth, Benedictow & Røed Larsen (2023)
  for six Norwegian cities.
- Lot sales linked to later sales of new houses: Ahlfeldt & McMillen (2020).
- Demolished single-family houses in Denmark are counted by BUILD (2022), without
  an analysis of land prices.

## Design

1. **Likely demolitions.** House sales where the stock register later shows a
   building from the year of sale or after, and the house sold was at least 10
   years older. Check against demolition records if available.
2. **Lot, then house.** Properties sold first as a lot and later with a house.
   The later price, less the indexed lot price, gives the implied value of the
   building.
3. Test whether that value varies by place, which the standard-house method in
   Paper II needs to know.
4. Compare the land values of Paper II with both sources, mainly in the capital.

## Data

`data/model_dataset.rds` holds both groups. Demolition dates from the building
register would help.

## Main risk

Demolitions are inferred from building years, and buyers who demolish choose
particular lots. If the test is convincing it may belong in Paper II.
