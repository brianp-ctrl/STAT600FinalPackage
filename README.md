
# STAT600FinalPackage

<!-- badges: start -->
<!-- badges: end -->

The goal of STAT600FinalPackage is to provide visualization tools for functional
regression models fitted with `refund::pffr()`. Its main function, `individual_pffr_plt()`, 
generates `ggplot2` trajectories comparing each subject's observed functional response against model-predicted curves—with 
options to include or exclude subject-level random effects (`include_re`), filter to specific individuals (`id`), and export plots directly to disk (`where_to_save`).

## Installation

You can install the development version of STAT600FinalPackage from [GitHub](https://github.com/brianp-ctrl/STAT600FinalPackage) with:

``` r
# install.packages("devtools")
devtools::install_github("brianp-ctrl/STAT600FinalPackage")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(STAT600FinalPackage)
library(refund)

set.seed(42)
t_grid <- seq(0, 1, length.out = 25)
sim_df <- data.frame(
  subject_id = factor(paste0("subj_", 1:4)),
  group = factor(c("A", "A", "B", "B"))
)

subj_re <- c(-0.8, 0.3, -0.4, 0.9)
sim_df$Y <- I(t(sapply(1:4, function(i) {
  shift <- ifelse(sim_df$group[i] == "B", 1.0, 0.0)
  sin(2 * pi * t_grid) + shift + subj_re[i] + rnorm(length(t_grid), sd = 0.2)
})))

fit <- pffr(Y ~ group + s(subject_id, bs = "re"), yind = t_grid, data = sim_df)

# Plot all subjects including subject-level random effects
individual_pffr_plt(fit, data = sim_df, id_col = "subject_id")

# Subset specific subjects and exclude random effects
individual_pffr_plt(
  fit,
  data = sim_df,
  id_col = "subject_id",
  id = c("subj_1", "subj_3"),
  include_re = FALSE
)
```

