# Paper II: land values from house sales and vacant-lot sales

The code compares three ways of valuing land on the same held-out lot sales:

- the **residual method**, which subtracts a building value from the price of a house,
- **hybrid** models, in which the predicted price of one standard house on every
  parcel is calibrated on lot sales,
- **vacant-lot** models, which use lot sales only.

## Order of the runs

```bash
Rscript run.R paper1-models       # Paper I's house-price models (slow, more than 16 GB per fold)
Rscript run.R paper2-matched      # Sections 11 and 12 of analysis.Rmd
Rscript run.R paper2-overlap      # Section 13
Rscript run.R paper2-further      # further_checks.R
Rscript run.R paper2-comparison   # model_comparison.R
```

The last three need the output of `paper2-matched`. Results go to
`output/paper2/saved_files_v2/`. All slow steps are cached under a fingerprint of
their inputs, so an interrupted run continues where it stopped, and a change to
data or code leads to new calculations and not to old results. Knitting
`analysis.Rmd` without options runs only setup and data diagnostics. Sections 5
to 10b are exploratory, are switched off by default, and no number in the paper
comes from them.

## Where the tables and figures come from

Listed by title, because the numbering may still change.

| Table or figure in the paper | Files in `saved_files_v2/` | Target |
|---|---|---|
| Accuracy of the residual, hybrid and vacant-lot models; the figure of the same sequence | `comparison_models`, `comparison_contrasts`, `comparison_chosen_value` | `paper2-comparison` |
| Hybrid and vacant-lot GAMs with the same terms | `matched_designs`, `matched_forward` | `paper2-matched` |
| Accuracy when nearby lot sales are removed; the same number removed at random | `matched_buffers`, `matched_random_removal`, `matched_removal_contrast`, `matched_training_counts`, `matched_repeated_removal` | `paper2-matched` |
| Accuracy by distance and standardised to the housing stock | `further_distance_bins`, `further_stock_weighted`, `further_stock_gain`, `further_stock_sensitivity`, `comparison_bins`, `comparison_mixture` | `paper2-further`, `paper2-comparison` |
| Shape of the land value curve, also by region | `matched_curves`, `matched_curve_levels`, `house_curves_by_type`, `matched_elasticities` | `paper2-matched` |
| Changing the standard house | `house_factors`, `house_change`, `house_shares`, `house_slopes`, `house_centring`, `house_cost` | `paper2-matched` |
| Land and building values of the housing stock; the same house in different regions | `comparison_stock`, `comparison_house_by_year`, `comparison_builder_per_m2`, `comparison_age`, `comparison_builder` | `paper2-comparison` |
| Stability and recalibration | `comparison_stability`, `comparison_windows`, `comparison_elasticities` | `paper2-comparison` |
| Each model chooses its own map; standard measures of assessment accuracy | `matched_tuned`, `matched_chosen_detail`, `matched_retuned_draws`, `matched_ratio_study` | `paper2-matched` |
| Residual kriging, pooled model, machine learning, advantage by region | `further_kriged_*`, `further_pooled`, `further_learners*`, `further_gain_by_region` | `paper2-further` |
| Sampling error in the price of the standard house | `further_covariance`, `further_halves`, `further_halves_accuracy` | `paper2-further` |
| Repeated lot sales, later house sales, view variables | `overlap_*` | `paper2-overlap` |

`matched_residual`, `matched_forward_lambda`, `matched_chosen_lambda`,
`matched_remaining_distance` and `matched_fast_property_check` support statements
in the text.

## Standard houses

The reference is a detached house of 140 m² built in 1970. The alternatives are a
new house (built in 2020 and never rebuilt), a small one and a large one, defined
in `standard_houses` in Section 3.2 of the notebook. Before an alternative is
used, the notebook counts the house sales that resemble it and stops if there are
fewer than 500. An earlier version of the new house was also registered as rebuilt
in 2020. Almost no sold house is registered that way, so its price was an
extrapolation, and the difference between a new and an old house was overstated.

## Other files

- `freeze_run.R`, `compare_runs.R`: freeze the tables of a run, and compare two runs.
- `land_model_extended.R`: an extended model that is not part of the paper.
- `../tests/test_paper2.R`: tests of the functions on simulated data.
