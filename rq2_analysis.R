#* Are the most disadvantaged riders 
#* (via rider type, income, and non-collegiate status) 
#* more likely to experience time-inconvenient journeys?
#* Use logistic and linear regression to determine predictive factors for respectively, 
#* the possibility that more than 50% of stops on a trip are inconvenient (logistic regression)
#* the association between numerical inconvenience (via inconvenience index scores)
#* and predictors of inconvenience 

# load cleaned data frames from the original sheet
source("basic_characteristics.R")
source("rq1_analysis.R")


#' use the date-route-trip key join to create per-trip inconvenience index using
#' both the ridership and otp dataset
#' reconstruct per-trip inconvenience index using date, trip, and run ID
#' @param otp_summary_dataset one row per stop dataset of RIPTA trips with necessary columns
#' Date, Route, Trip, and inconv_categorical
#' this dataset is transformed from the original per-stop dataset (otp_transformed) in basic_characteristics.R
#' @param ridership_dataset one row per rider dataset of individual RIPTA riders with necessary columns
#' Ride_ID, Date, Time, Route, Trip, Type, Low_Income, College, RunId, Ride_Count, disadvantaged_status
#' dataset is transformed from original per-rider dataset (ridership_transformed) in basic_characteristics.R 
#' @return joined one-row-per-trip dataset consisting of route, trip, date, total number of riders,
#'  


build_rq2_dataset <- function(otp_summary_dataset, ridership_dataset){
  needed_otp <- c("Date", "Route", "Trip", "inconv_categorical")
  if (!is.data.frame(otp_summary_dataset) || !all(needed_otp %in% names(otp_summary_dataset))) {
    stop("`otp_summary_dataset` must have columns: Date, Route, Trip, and inconv_categorical.")
  }
  
  needed_ridership <- c("Ride_ID", 
                        "Date", 
                        "Time", 
                        "Route", 
                        "Trip", 
                        "Type",
                        "Low_Income", 
                        "College",
                        "RunId", 
                        "Ride_Count", 
                        "disadvantaged_status"
                        )
  
  
  if (!is.data.frame(ridership_dataset) || !all(needed_ridership %in% names(ridership_dataset))) {
    stop("`ridership_dataset` must have columns: Ride_ID, Date, Time, Route, Trip, Type, Low_Income, College, RunId, Ride_Count, disadvantaged_status.")
  }
  
  #* adding variables pertaining to inconvenience:
  #* inconv_count: number of inconvenient stops in each trip (where inconvenience is a delay >300 sec or
  #* early arrival >300 sec)
  #* inconv_pct: percentage of inconvenient stops in a trip's total stops
  #* inconv_cat_50: binary variable where 0 represents a trip where 50% or more stops are inconvenient
  #* inconvenience index: defined in rq1_analysis.R
  per_trip_otp <- otp_summary_dataset |> 
    select(Date, Route, Trip, RunId, Delay_Sec, inconv_categorical) |> 
    group_by(Date, Route, Trip) |> 
    summarise(
      total_stops = n(),
      inconv_count = sum(inconv_categorical == "inconvenient", na.rm = TRUE),
      inconv_pct = inconv_count / total_stops,
      inconv_cat_50 = case_when(
        inconv_pct >= 0.5 ~ 0,
        .default = 1
      ),
      p = inconv_count / total_stops,
      d_0 = ifelse(
        inconv_count > 0,
        mean(abs(Delay_Sec[inconv_categorical == "inconvenient"]), na.rm = TRUE),
        0
      ),
      inconv_index = p * d_0,
      .groups = "drop"
    )
  
  
  # adding variables pertaining to rider disadvantage
  per_trip_ridership <- ridership_dataset  |> 
    select(Ride_ID,
           Date, 
           Time, 
           Route, 
           Trip, 
           Type, 
           Low_Income, 
           College, 
           RunId, 
           Direction, 
           Ride_Count, 
           disadvantaged_status) |> 
    group_by(Route, Trip, Date) |> 
    summarise(
      total_riders      = sum(Ride_Count, na.rm = TRUE),
      pct_disabled      = sum(Ride_Count[Type == "Disabled"], na.rm = TRUE) / total_riders,
      pct_senior        = sum(Ride_Count[Type == "Senior"], na.rm = TRUE) / total_riders,
      pct_low_income    = sum(Ride_Count[Low_Income == 1], na.rm = TRUE) / total_riders,
      pct_disadvantaged = sum(Ride_Count[disadvantaged_status == "Yes"], na.rm = TRUE) / total_riders,
      pct_college       = sum(Ride_Count[College == 1], na.rm = TRUE) / total_riders,
      colleges_represented = paste(unique(College), collapse = ", "),
      .groups = "drop"
    )
  
  # join the trip profiles for each element
  # NB!: join should only keep trips with delay lengths and ridership data
  # any stops or rides without route, date, and trip will be deleted
  
  trip_otp_joined_data <- inner_join(per_trip_ridership, per_trip_otp, by = c("Route", "Date", "Trip"))
  return(trip_otp_joined_data)
}




# change these predictor names based on your original dataset!
predictor_names <- c("pct_disabled",
                     "pct_senior",
                     "pct_low_income",
                     "pct_disadvantaged",
                     "pct_college",
                     "total_riders") 

# change these names based on your original dataset!
categorical_inconvenience <- "inconv_cat_50"
numerical_inconvenience <- "inconv_index"

#' Conducting factor analysis based on a set of predictors to assess inconvenience
#' Can use a variable set of predictors as long as they're in the underlying dataset, which is checked
#' The goal of this factor analysis is to inform the development of a generalized linear model
#' with the individual factors as predictors of categorical inconvenience, and a linear regression
#' with the factors as predictors of numerical inconvenience (the inconvenience index)
#' These factors are intended to generate latent factors from the diverse set of predictors that can be
#' used to describe any transit problems


#' Generate the ideal number of factors based on the number of predictors
#' @param predictors character vector of predictor variables in the dataset
#' @param categorical_inconvenience binary numeric (0 or 1) vector
#' @param numerical_inconvenience numeric vector
#' @param dataset data frame consisting of predictors, categorical and numerical inconvenience vectors
#' @return list with two elements:
#'$fa_data, the dataset with which to conduct factor analysis with
#'$factors, the number of factors with which to conduct a factor loading

generate_number_of_factors <- function(predictors, 
                                     categorical_inconvenience, 
                                     numerical_inconvenience, 
                                     dataset){
  
  
  fa_data <- dataset |>  
    select(all_of(predictor_names)) |>  
    mutate(across(everything(), as.numeric)) |>  
    filter(if_all(everything(), is.finite)) |>  
    select(where(~ sd(.x) > 0))
  
  fa_basis <- psych::fa.parallel(fa_data, fa = "fa", fm = "ml")
  
  return(
    list(
    fa_data = fa_data,
    factors = fa_basis$nfact
    )
  )
}




#' Create a factor analysis based on the number of factors that are generated by generate_number_of_factors
#' Will conduct complete factor analysis cycle, 
#' Need the number of factors and the dataset from the factor analysis
#' @param nfact integer, need a number of factors from the factor analysis
#' @param dataset cleaned dataset to conduct factor analysis with (output from generate_number_of_factors)
#' @return list with three elements
#' \describe{
#' \item {loadings}: loadings that go into the factor analysis with nfact factors
#' \item {plot}: graphical plot with individual predictor loadings across each factor
#' \item {factor_dataset}: original dataset generated by generate_number_of_factors

conduct_factor_analysis <- function(nfact, dataset){
  if(!is.numeric(nfact)){
    stop("nfact must be an integer.")
  }
  
  
  
  fit_fa <- psych::fa(dataset, 
                      nfactors = nfact, 
                      rotate = "oblimin", 
                      fm = "ml", 
                      scores = "regression")
  
  loadings_df <- as.data.frame(unclass(fit_fa$loadings)) |>
    tibble::rownames_to_column("predictor") |>
    tidyr::pivot_longer(
      cols = -predictor,
      names_to = "factor",
      values_to = "loading"
    )
  
  loadings_plot <- ggplot(loadings_df, aes(x = factor, y = predictor, fill = loading)) +
    geom_tile() +
    geom_text(aes(label = sprintf("%.2f", loading)), size = 3) +
    scale_fill_gradient2(
      low = "blue", mid = "white", high = "red",
      midpoint = 0, limits = c(-1, 1)
    ) +
    labs(x = NULL, y = NULL, fill = "Loading") +
    theme_minimal()
  
  factor_scores <- as.data.frame(fit_fa$scores)
  names(factor_scores) <- paste0("Factor", seq_len(ncol(factor_scores)))
  model_data <- bind_cols(dataset, factor_scores)
  
  return(list(
    loadings = fit_fa$loadings,
    plot = loadings_plot,
    factor_dataset = model_data
    
    )
    )
}



#' Fit a logistic regression using factor scores
#'
#' Fits a binomial logistic regression using the factor-score columns in
#' `factor_dataset`, then calculates predicted probabilities and an ROC curve.
#' The input is typically the `factor_dataset` element returned by
#' `conduct_factor_analysis()`.
#'
#' @param outcome Character string giving the name of the binary outcome column.
#' @param factor_dataset Dataset containing the outcome and factor-score columns.
#' @param factors Character vector of factor-score column names. Defaults to
#'   columns named `Factor1`, `Factor2`, and so on. Latent column, doesn't need to be specified
#' @return A list with five elements:
#'   \describe{
#'     \item{model}: The fitted logistic regression model.
#'     \item{summary}: The model summary.
#'     \item{factor_dataset}: The input dataset with predicted probabilities added
#'       as `predicted_inconv`.
#'     \item{roc_fit}: The ROC fit.
#'     \item{roc_plot}: The ROC curve plot.
#'   }
conduct_factor_logistic_regression <- function(
    outcome,
    factor_dataset,
    factors = grep("^Factor[0-9]+$", names(factor_dataset), value = TRUE)
) {
  if (!is.character(outcome) || length(outcome) != 1L ||
      !outcome %in% names(factor_dataset)) {
    stop("outcome must be the name of a column in factor_dataset.")
  }
  
  if (!length(factors) || !all(factors %in% names(factor_dataset))) {
    stop("factors must name one or more columns in factor_dataset.")
  }
  
  # glm's binomial family requires a binary outcome (0 or 1)
  y <- factor_dataset[[outcome]]
  if (length(unique(stats::na.omit(y))) != 2L) {
    stop("The outcome must have exactly two observed values.")
  }
  
  model_formula <- stats::reformulate(factors, response = outcome)
  
  model <- stats::glm(
    model_formula,
    data = factor_dataset,
    family = stats::binomial()
  )
  
  model_summary <- summary(model)
  
  # Predictions are NA for rows omitted from the model due to missing values.
  factor_dataset$predicted_inconv <- stats::predict(
    model,
    newdata = factor_dataset,
    type = "response"
  )
  
  valid_rows <- stats::complete.cases(
    factor_dataset[, c(outcome, factors), drop = FALSE]
  )
  
  roc_fit <- pROC::roc(
    response = factor_dataset[[outcome]][valid_rows],
    predictor = factor_dataset$predicted_inconv[valid_rows],
    quiet = TRUE
  )
  
  roc_plot <- pROC::ggroc(roc_fit) +
    ggplot2::labs(
      title = paste0("ROC curve; AUC = ", round(as.numeric(pROC::auc(roc_fit)), 3)),
      x = "Specificity",
      y = "Sensitivity"
    ) +
    ggplot2::theme_minimal()
  
  list(
    model = model,
    summary = model_summary,
    factor_dataset = factor_dataset,
    roc_fit = roc_fit,
    roc_plot = roc_plot
  )
}






#' Fit a linear model using factor scores
#'
#' Fits a linear regression for a continuous outcome using factor scores,
#' calculates predictions and residuals, and creates observed-versus-predicted
#' and residual diagnostic plots.
#'
#' @param dataset Data frame containing the outcome and factor-score columns.
#' @param outcome Character string naming the continuous outcome column.
#' @param factors Character vector naming the factor-score predictor columns.
#' @return A list with five elements:
#'   \describe{
#'     \item{model} The fitted linear model
#'     \item{summary} The model summary
#'     \item{factor_dataset} The input data with predicted values and residuals
#'     \item{prediction_plot} Observed-versus-predicted plot
#'     \item{residual_plot} Residuals-versus-predicted plot
#'   }
conduct_linear_factor_analysis <- function(
    dataset,
    outcome = "inconv_index",
    factors = grep("^Factor[0-9]+$", names(factor_dataset), value = TRUE)
) {
  if (!outcome %in% names(dataset)) {
    stop("The outcome column was not found in dataset.")
  }
  
  if (!all(factors %in% names(dataset))) {
    stop("One or more factor columns were not found in dataset.")
  }
  
  if (!is.numeric(dataset[[outcome]])) {
    stop("The outcome column must be numeric.")
  }
  
  model_formula <- stats::reformulate(factors, response = outcome)
  
  linear_model <- stats::lm(
    model_formula,
    data = dataset
  )
  
  prediction_column <- if (outcome == "inconv_index") {
    "predicted_inconv_index"
  } else {
    paste0("predicted_", outcome)
  }
  
  dataset[[prediction_column]] <- stats::predict(
    linear_model,
    newdata = dataset
  )
  
  # Calculate residuals only for rows used by the model; leave others as NA.
  dataset$residual <- NA_real_
  model_rows <- match(
    rownames(stats::model.frame(linear_model)),
    rownames(dataset)
  )
  dataset$residual[model_rows] <- stats::residuals(linear_model)
  
  plot_data <- dataset |>
    dplyr::filter(
      !is.na(.data[[outcome]]),
      !is.na(.data[[prediction_column]])
    )
  
  prediction_plot <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data[[outcome]],
      y = .data[[prediction_column]]
    )
  ) +
    ggplot2::geom_point(alpha = 0.35) +
    ggplot2::geom_smooth() +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::labs(
      x = paste("Observed", outcome),
      y = "Predicted inconvenience index value",
      title = "Observed vs. predicted inconvenience index"
    ) +
    ggplot2::theme_minimal()
  
  residual_plot <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data[[prediction_column]],
      y = residual
    )
  ) +
    ggplot2::geom_point(alpha = 0.35) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::geom_smooth(
      se = FALSE,
      color = "steelblue"
    ) +
    ggplot2::labs(
      x = "Predicted inconvenience index value",
      y = "Residual (observed - predicted)",
      title = "Residuals vs. predicted values"
    ) +
    ggplot2::theme_minimal()
  
  list(
    model = linear_model,
    summary = summary(linear_model),
    factor_dataset = dataset,
    prediction_plot = prediction_plot,
    residual_plot = residual_plot
  )
}
