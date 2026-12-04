utils::globalVariables(c("yind", "Value", "Type", "curve_id", "condition"))

#' Plot of Individual Actual vs. Predicted for pffr Model.
#'
#' @param model pffr() model from refund package that is fitted by the user.
#' @param data data that user used to fit the model. Make sure that this includes
#' functional response matrix (matching the response variable in \code{model}'s formula),
#' the subject ID column specified by \code{id_col}, and all the features that were used in the model.
#' @param id_col name of the column that has individual's id. This package will produce
#' plots for each of the id in the column of this chosen column.
#' @param id Optional vector of specific subject IDs to plot. If you would like to see only a
#' specific individuals rather than all the plots across all individual,
#' you can provide the specific ids here to view the plots of only selected few. Defaults to \code{NULL}.
#' @param include_re Logical input to decide whether to include subject random effects. Defaults to \code{TRUE}.
#' @param where_to_save Optional directory path to save the plot PNG. Defaults to \code{NULL}.If the specified
#'   directory does not exist, it will be created recursively and a warning
#'   will be issued to notify the user of the filesystem modification.
#' @param condition_col Optional column name specifying treatment/condition levels when
#' subjects have repeated measurements across conditions. Defaults to \code{NULL}.
#'
#' @returns A \code{ggplot} object.
#' @export
#'
#' @examples
#' library(refund)
#' set.seed(42)
#' t_grid <- seq(0, 1, length.out = 20)
#' sim_df <- data.frame(
#'   subject_id = factor(paste0("subj_", 1:4)),
#'   group = factor(c("A", "A", "B", "B"))
#' )
#' sim_df$Y <- I(matrix(rnorm(80), nrow = 4, ncol = 20))
#' fit <- refund::pffr(Y ~ group + s(subject_id, bs = "re"), yind = t_grid, data = sim_df)
#' individual_pffr_plt(fit, data = sim_df, id_col = "subject_id")
#'
#'
individual_pffr_plt = function(model,
                               data,
                               id_col,
                               id = NULL,
                               condition_col = NULL,
                               include_re = TRUE,
                               where_to_save = NULL){

  # Let's check few things before we get to plotting

  # First, let's check if the model is indeed pffr() model
  if (!inherits(model, "pffr")) {
    stop("`model` must be a fitted object from `refund::pffr()`.")
  }

  # Next, let's check if the given id is in the column of data
  if (!id_col %in% names(data)) {
    stop(sprintf("Column '%s' not found in `data`.", id_col))
  }

  # Let's check that condition_col exists in data if supplied
  if (!is.null(condition_col) && !condition_col %in% names(data)) {
    stop(sprintf("Column '%s' not found in `data`.", condition_col))
  }
  # Now, let's extract domain index and actual response variable
  yind = model$pffr$yind
  response_name = all.vars(stats::formula(model))[1]
  y_actual = as.matrix(data[[response_name]])

  # Getting predicted values.
  # We can do two things here as i did in my code!
  # 1. predict ignoring the random effect of individual subject
  # 2. predict including the random effect of individual subject
  # By default, let's include random effect of individual
  if(include_re == TRUE){
    y_pred <- stats::predict(model, newdata = data, reformat = TRUE)
  }else{
    # We are getting the smooth label of given individual.(To have an exact expression to exclude in predict funtion)
    smooth_labels <- vapply(model$smooth, function(x) x$label, character(1))
    re_terms <- unname(grep(paste0("\\b", id_col, "\\b"), smooth_labels, value = TRUE))

    # Let's make sure there even was individual fitted in the model
    if (length(re_terms) > 0) {
      y_pred <- do.call(
        stats::predict,
        list(object = model, newdata = data, exclude = re_terms, reformat = TRUE)
      )
    } else {
      y_pred <- stats::predict(model, newdata = data, reformat = TRUE)
    }
  }
  # We are going to also get rid of predictions that the actual values do not exist
  y_pred[is.na(y_actual)] <- NA


  ############### Daata Preparation for plotting

  n_obs = nrow(y_actual)
  n_window = length(yind)

  base_df = data.frame(
    curve_id = rep(seq_len(n_obs), n_window),
    id = rep(data[[id_col]], n_window),
    condition = if (!is.null(condition_col)) rep(data[[condition_col]], n_window) else NA,
    yind = rep(yind, each = n_obs),
    Actual = as.vector(y_actual),
    Predicted = as.vector(y_pred),
    stringsAsFactors = FALSE
  )

  # id is given when a user want specific individual!
      if (!is.null(id)) {
        # filtering base_df to have only id that user specified
        base_df <- base_df[base_df$id %in% id, , drop = FALSE]
      }

      base_df <- base_df[!is.na(base_df$Actual) | !is.na(base_df$Predicted), , drop = FALSE]

  # Now creating data frame for plotting...
      plot_df <- rbind(
        data.frame(curve_id = base_df$curve_id, id = base_df$id, condition = base_df$condition, yind = base_df$yind, Type = "Actual", Value = base_df$Actual),
        data.frame(curve_id = base_df$curve_id, id = base_df$id, condition = base_df$condition, yind = base_df$yind, Type = "Predicted", Value = base_df$Predicted)
      )


  # Creating plots now
  if (!is.null(condition_col)) {
    p <- ggplot2::ggplot(plot_df,
                         ggplot2::aes(x = yind,
                                      y = Value,
                                      color = factor(condition),
                                      linetype = Type,
                                      group = interaction(curve_id, Type))) +
      ggplot2::geom_line(linewidth = 0.8) +
      ggplot2::facet_wrap(~ id) +
      ggplot2::labs(x = "Functional Index (t)", y = response_name, color = condition_col) +
      ggplot2::theme_bw()
  }else{
    p <- ggplot2::ggplot(
      plot_df,
      ggplot2::aes(
        x = yind,
        y = Value,
        color = Type,
        linetype = Type,
        group = interaction(curve_id, Type)
      )
    ) +
      ggplot2::geom_line(linewidth = 0.8) +
      ggplot2::facet_wrap(~ id) +
      ggplot2::labs(x = "Functional Index (t)", y = response_name) +
      ggplot2::theme_bw()
}

  # Now saving the plots produced!

    # If the path to download is provided
    if (!is.null(where_to_save)) {
      # If the provided directory does not exist, we are creating it for the user
      if (!dir.exists(where_to_save)) {
        warning(
          sprintf("Directory '%s' does not exist; creating it now.", where_to_save),
          call. = FALSE
        )
        dir.create(where_to_save, recursive = TRUE)
      }
      ggplot2::ggsave(
        filename = file.path(where_to_save, "individual_pffr_plt.png"),
        plot = p,
        width = 8,
        height = 6
      )
    }

      return(p)
}
