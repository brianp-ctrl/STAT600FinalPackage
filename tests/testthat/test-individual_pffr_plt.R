# Tests for individual_pffr_plt()

skip_if_not_installed("refund")
skip_if_not_installed("ggplot2")

# Setting up the data

# in this setting, we have individuals and also have one main effect: which is group (A or B)

set.seed(42)
t_grid <- seq(0, 1, length.out = 10)
sim_df <- data.frame(
  subject_id = factor(paste0("subj_", 1:4)),
  group = factor(c("A", "A", "B", "B"))
)
sim_df$Y <- matrix(rnorm(40), nrow = 4, ncol = 10)

fit <- suppressMessages(suppressWarnings(
  refund::pffr(
    Y ~ group + s(subject_id, bs = "re"),
    yind = t_grid,
    data = sim_df
  )
))



################ Testing...

test_that("include_re = FALSE excludes random effects cleanly", {
  p_with_re <- individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", include_re = TRUE)
  p_no_re   <- individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", include_re = FALSE)

  expect_s3_class(p_no_re, "ggplot")

  # predictions without subject random effects should differ from predictions that we got including subject random effect!
  pred_with <- subset(p_with_re$data, Type == "Predicted")$Value
  pred_no   <- subset(p_no_re$data, Type == "Predicted")$Value
  expect_false(isTRUE(all.equal(pred_with, pred_no)))
})



# Testing if the error is thrown properly when the wrong argument is given.
test_that("input validation throws informative errors for invalid arguments", {
  expect_error(
    individual_pffr_plt(lm(mpg ~ wt, data = mtcars), data = sim_df, id_col = "subject_id"),
    "`model` must be a fitted object from `refund::pffr\\(\\)`"
  )

  expect_error(
    individual_pffr_plt(fit, data = sim_df, id_col = "wrong_col"),
    "Column 'wrong_col' not found in `data`"
  )

  expect_error(
    individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", condition_col = "missing_cond"),
    "Column 'missing_cond' not found in `data`"
  )
})


# Testing if it is plotting only specified individual if given.
test_that("id argument filters plot data to requested subjects only", {
  p_sub <- individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", id = c("subj_1", "subj_3"))

  expect_s3_class(p_sub, "ggplot")
  expect_equal(sort(unique(as.character(p_sub$data$id))), c("subj_1", "subj_3"))
})




# Testing if the missing values are properly not shown & Testing if the file is saved on the proper directory
test_that("missing response values are masked and where_to_save writes PNG cleanly", {
  sim_na <- sim_df
  sim_na$Y[1, 8:10] <- NA

  tmp_dir <- file.path(tempdir(), "pffr_plt_test_out")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  p_na <- individual_pffr_plt(fit, data = sim_na, id_col = "subject_id", where_to_save = tmp_dir)

  # Unobserved windows for subj_1 should be dropped rather than extrapolated
  subj1_times <- subset(p_na$data, id == "subj_1" & Type == "Predicted")$yind
  expect_equal(length(subj1_times), 7)

  # PNG file should be created in the requested directory
  expect_true(file.exists(file.path(tmp_dir, "individual_pffr_plt.png")))
})


# Testing if the products we get including individual random effect or not are indeed different.
test_that("include_re = FALSE excludes random effects cleanly", {
  p_with_re <- individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", include_re = TRUE)
  p_no_re   <- individual_pffr_plt(fit, data = sim_df, id_col = "subject_id", include_re = FALSE)

  pred_with <- subset(p_with_re$data, Type == "Predicted")$Value
  pred_no   <- subset(p_no_re$data, Type == "Predicted")$Value
  expect_false(isTRUE(all.equal(pred_with, pred_no)))
})
