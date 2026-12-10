# ------------------------------------------------------------------------------
# Fitting helpers: fit_fold() and fit_ensemble()
#
# Moved verbatim from Analysis.Rmd (Section 3.1) so that several papers
# can share it. Sourced into the notebook environment with
#   source(here::here("R", "<file>"), local = knitr::knit_global())
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# Generic function for fitting one cross-validation fold
# ------------------------------------------------------------------------------

fit_fold <- function(i,
                     data,
                     formula,
                     fraction = 1.0,
                     checkpoint_prefix = NULL,
                     save_checkpoint = TRUE) {

  training_subset <- data %>% filter(validation_set != i)

  if (fraction < 1.0) {

    training_subset <- training_subset %>%
                       group_by(municipality_type) %>%
                       arrange(.rand, .by_group = TRUE) %>%
                       slice_head(prop = fraction) %>%
                       ungroup()
  }

  model <- bam(formula = formula,
               data = training_subset,
               chunk.size = nrow(training_subset),
               family = tw(link = "log"),
               method = "fREML")

  if (save_checkpoint && !is.null(checkpoint_prefix)) {

    filename <- sprintf("%s_fold%d_frac%.2f.rds",
                        checkpoint_prefix,
                        i,
                        fraction)

    saveRDS(model, file = file.path("checkpoints", filename))
    
  }

  model
}


# ------------------------------------------------------------------------------
# Generic function for fitting all cross-validation folds
# ------------------------------------------------------------------------------

fit_ensemble <- function(data,
                         formula,
                         N,
                         fraction = 1.0,
                         checkpoint_prefix = NULL) {

  models <- future_lapply(seq_len(N),
                          function(i) {
                          fit_fold(i = i,
                                   data = data,
                                   formula = formula,
                                   fraction = fraction,
                                   checkpoint_prefix = checkpoint_prefix)})

  names(models) <- paste0("Model", seq_len(N))

  models
}
