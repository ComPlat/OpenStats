errorClass <- R6::R6Class("errorClass", # not exported via env_lc_V1_2 as engine tests whether the result inherits from errorClass
  public = list(
    error_message = NULL,
    object = NULL,
    initialize = function(error_message = NULL) {
      self$error_message <- error_message
    },
    isNull = function() {
      if (is.null(self$error_message)) {
        return(TRUE)
      }
      return(FALSE)
    }
  )
)

env_lc_V1_2 <- new.env(parent = getNamespace("OpenStats"))
shapenumber <- function(num) {
  if (is.finite(num)) {
    res <- signif(num)
  } else {
    res <- NA
  }
  return(res)
}
env_lc_V1_2$shapenumber <- shapenumber

# calculates the robust 68th percentile of the residuals
# adapted from Motulsky HJ, Brown RE, BMC Bioinformatics 2006, 7:123
robust_68_percentile <- function(residuals) {
  res <- abs(residuals)
  res_sorted <- sort(res)
  res_percentiles <- (seq_len(length(res_sorted)) / length(res_sorted))
  index <- min(which(res_percentiles > 0.6825))
  x <- c(res_percentiles[index - 1], res_percentiles[index])
  y <- c(res_sorted[index - 1], res_sorted[index])
  m <- lm(y ~ x)
  x <- 0.6825
  y <- predict(m, as.data.frame(x))
  return(y)
}
env_lc_V1_2$robust_68_percentile <- robust_68_percentile

# calculates the robust standard deviation of the residuals (RSDR)
# with correction for degrees of freedom
# adapted from Motulsky HJ, Brown RE, BMC Bioinformatics 2006, 7:123
# robust_standard_deviation_residuals = env_lc_V1_2$rsdr
rsdr <- function(residuals, number_of_coefficients_fitted) {
  resids <- as.numeric(residuals)
  resids <- na.omit(residuals)
  N <- length(resids)
  env_lc_V1_2$robust_68_percentile(residuals) *
    N / (N - number_of_coefficients_fitted)
}
env_lc_V1_2$rsdr <- rsdr

get_residuals <- function(model, type) {
  if (type == "continuous") {
    return(residuals(model))
  }
  resids <- residuals(model) # y - mu, raw
  mu <- fitted(model)
  eps <- .Machine$double.eps
  if (type %in% c("binomial", "quantal")) {
    n <- weights(model)
    if (is.null(n)) n <- 1L
    mu <- pmin(pmax(mu, eps), 1 - eps)
    resids / sqrt(mu * (1 - mu) / n)
  } else if (type == "Poisson") {
    resids / sqrt(pmax(mu, eps))
  } else {
    stop("unsupported type: ", type)
  }
}
env_lc_V1_2$get_residuals <- get_residuals

# false discovery rate (FDR) approach,
# returns a T/F vector for selection of valid data points
# adapted from Motulsky HJ, Brown RE, BMC Bioinformatics 2006, 7:123
false_discovery_rate <- function(model, type) {
  res <- env_lc_V1_2$get_residuals(model, type)
  N <- length(res)
  K <- length(coef(model))
  df <- data.frame(id = seq_along(res), res = res)
  df$res_abs <- abs(res)
  df <- df[order(df$res_abs), ]
  df$i <- seq_len(N)
  Q <- 0.01
  df$alpha <- Q * (N - (df$i - 1)) / N
  if (type == "continuous") {
    R <- env_lc_V1_2$rsdr(res, K)
    df$stat <- df$res_abs / R
    df$P <- 2 * pt(-abs(df$stat), df = N - K)
  } else {
    df$stat <- df$res
    df$P <- 2 * pnorm(-abs(df$stat))
  }
  df$include <- !(df$P < df$alpha & df$i / N >= 0.7)
  df <- df[order(df$id), ]
  df$include
}
env_lc_V1_2$false_discovery_rate <- false_discovery_rate

check_fit <- function(model, ic_percentage, min_conc, max_conc,
                      min_abs, max_abs, substance_name, unit, type) {
  if (model$fit$convergence != TRUE) {
    return(errorClass$new(paste(
      substance_name,
      "Model did not converge"
    )))
  }
  b <- coefficients(model)[1] # Hill coefficient
  c <- coefficients(model)[2] # asymptote 1
  d <- coefficients(model)[3] # asymptote 2
  e <- coefficients(model)[4] # IC50
  RSE <- summary(model)$rseMat[1] # residual standard error estimated
  Response_lowestdose_predicted <- predict(
    model, data.frame(conc = min_conc),
    se.fit = FALSE
  )[1]
  Response_highestdose_predicted <- predict(
    model, data.frame(conc = max_conc),
    se.fit = FALSE
  )[1]
  Response_difference <- abs(
    Response_lowestdose_predicted - Response_highestdose_predicted
  )
  HillCoefficient <- b
  ed_res <- drc::ED(
    model,
    respLev = ic_percentage,
    interval = "delta",
    level = 0.95,
    type = "relative",
    display = FALSE
  )
  IC_relative <- ed_res[1, 1]
  Problems <- ""
  if (Response_difference < 0.25) {
    Problems <- paste(Problems,
      "Response Difference lower than 25%", collapse = " , "
    )
  } else if (IC_relative > max_conc) {
    Problems <- paste(Problems,
      "IC larger than highest measured concentration", collapse = " , "
    )
  } else if (IC_relative < min_conc) {
    Problems <- paste(Problems,
      "IC lower than lowest measured concentration", collapse = " , "
    )
  } else if (type != "continuous") {
    Problems <- paste(
      Problems,
      "Global p-value not available for non-continuous drm fits"
    )
  }

  IC_relative_lower <- ed_res[1, 3]
  IC_relative_higher <- ed_res[1, 4]
  if (type == "continuous") {
    p_value <- drc::noEffect(model)[3]
  } else {
    p_value <- NA
  }
  Response_lowestdose_predicted <- env_lc_V1_2$shapenumber(Response_lowestdose_predicted)
  Response_highestdose_predicted <- env_lc_V1_2$shapenumber(Response_highestdose_predicted)
  HillCoefficient <- env_lc_V1_2$shapenumber(HillCoefficient)
  IC_relative <- env_lc_V1_2$shapenumber(IC_relative)
  IC_relative_lower <- env_lc_V1_2$shapenumber(IC_relative_lower)
  IC_relative_higher <- env_lc_V1_2$shapenumber(IC_relative_higher)
  pIC <- env_lc_V1_2$shapenumber(-log10(IC_relative))
  p_value <- env_lc_V1_2$shapenumber(p_value)
  outvar <- data.frame(
    name = substance_name,
    Response_lowestdose_predicted = Response_lowestdose_predicted,
    Response_highestdose_predicted = Response_highestdose_predicted,
    HillCoefficient = HillCoefficient,
    asymptote_one = c, asymptote_two = d,
    IC_relative = IC_relative, IC_relative_lower = IC_relative_lower, IC_relative_higher = IC_relative_higher,
    unit = unit, pIC = pIC,
    RSE = RSE, p_value = p_value, Problems = Problems
  )
  names(outvar)[7:9] <- c(
    paste0("IC_", ic_percentage, "_relative"),
    paste0("IC_", ic_percentage, "_relative_lower"),
    paste0("IC_", ic_percentage, "_relative_higher")
  )

  return(outvar)
}
env_lc_V1_2$check_fit <- check_fit

drawplot_only_raw_data <- function(df, abs_col, conc_col, title, unit) {
  conc <- function() stop("Should never be called") # Please R CMD check

  data_measured <- data.frame(conc = df[, conc_col], abs = df[, abs_col])
  p <- ggplot() +
    geom_boxplot(
      data = data_measured,
      aes(x = conc, y = abs, group = conc)
    ) +
    geom_point(
      data = data_measured,
      aes(x = conc, y = abs)
    ) +
    xlab(paste0("Concentration [", unit, "]")) +
    ylab("Viability") +
    ggtitle(title)
  return(p)
}
env_lc_V1_2$drawplot_only_raw_data <- drawplot_only_raw_data

drawplot <- function(df, abs_col, conc_col, unit, model, valid_points, title,
                     IC_relative, IC_relative_lower, IC_relative_higher,
                     islog_x, islog_y) {

  conc <- function() stop("Should never be called") # Please R CMD check

  min_conc <- min(df[, conc_col])
  max_conc <- max(df[, conc_col])
  # Log-spaced so the curve stays smooth on a log x-axis; a fixed step
  # leaves one straight segment over the lowest decade(s)
  grid <- if (min_conc > 0) {
    exp(seq(log(min_conc), log(max_conc), length.out = 300))
  } else {
    seq(min_conc, max_conc, length.out = 300)
  }
  plotFct <- (model$curve)[[1]]
  res <- plotFct(grid)
  data <- data.frame(
    abs = res,
    conc = grid
  )
  p <- env_lc_V1_2$drawplot_only_raw_data(df, abs_col, conc_col, title, unit) +
    geom_line(data = data, aes(x = conc, y = abs))
  max_conc <- max(df[, conc_col]) +
    0.1 * (max(df[, conc_col]) - min(df[, conc_col]))
  min_conc <- min(df[, conc_col]) - 0.1 * min(df[, conc_col])
  xmin <- IC_relative_lower
  xmax <- IC_relative_higher
  if (!is.na(xmin) && !is.na(xmax)) {
    ymin <- min(df[, abs_col])
    ymax <- max(df[, abs_col])
    yrange <- ymax - ymin
    butt_height <- yrange * 0.1
    ymedian <- median(df[, abs_col])
    if (xmin > min_conc && xmax < max_conc) {
      p <- p + geom_errorbarh(
        aes(
          xmin = xmin,
          xmax = xmax, y = ymedian
        ),
        colour = "darkred", height = butt_height
      )
    } else {
      p <- p + labs(caption = "Confidence intervall not in conc. range") +
        theme(
          plot.caption =
            element_text(color = "darkred", face = "italic", size = 8)
        )
    }
  } else {
    p <- p + labs(caption = "Confidence intervall could not be calculated") +
      theme(
        plot.caption =
          element_text(color = "darkred", face = "italic", size = 8)
      )
  }
  if (islog_x) {
    p <- p + scale_x_log10()
  }
  if (islog_y) {
    p <- p + scale_y_log10()
  }
  return(p)
}
env_lc_V1_2$drawplot <- drawplot

ic_internal <- function(df, ic_percentage, abs, conc,
                          title, islog_x, islog_y, unit, type) {
  model <- drc::drm(abs ~ conc,
    data = df, fct = drc::LL.4(),
    robust = "median", type = type
  )
  valid_points <- env_lc_V1_2$false_discovery_rate(model, type)
  model <- drc::drm(abs ~ conc,
    data = df,
    subset = valid_points,
    start = model$coefficients,
    fct = drc::LL.4(), robust = "mean", type = type
  )
  res <- env_lc_V1_2$check_fit(
    model, ic_percentage, min(df[, conc]),
    max(df[, conc]), min(df[, abs]), max(df[, abs]), title, unit, type
  )
  p <- env_lc_V1_2$drawplot(
    df, abs, conc, unit, model, valid_points, title,
    res[[7]], res[[8]], res[[9]],
    islog_x, islog_y
  )
  return(list(res, p))
}
env_lc_V1_2$ic_internal <- ic_internal

check_dr_df <- function(df, abs_col,
                        conc_col, substance_name_col) {
  if (!is.character(df[, substance_name_col]) &&
    !is.factor(df[, substance_name_col])) {
    return(errorClass$new("The substance names are not character"))
  }
  substances <- unique(df[, substance_name_col]) # is this even possible?
  if (length(substances) < 1) {
    return(errorClass$new("The data for compounds seems to be missing"))
  }
  if (!is.numeric(df[, abs_col])) {
    return(errorClass$new("The absorbance data is not numerical"))
  }
  return(NULL)
}
env_lc_V1_2$check_dr_df <- check_dr_df

transform_conc_dr <- function(conc_col) {
  temp_conc <- as.numeric(conc_col)
  if (all(is.na(temp_conc))) {
    return(errorClass$new(
      "The concentration data cannot be converted to numerical"
    ))
  }
  if (!is.numeric(temp_conc)) {
    return(errorClass$new("The concentration data is not numerical")) # is this even possible?
  }
  return(temp_conc)
}
env_lc_V1_2$transform_conc_dr <- transform_conc_dr

ic <- function(df, ic_percentage, abs_col, conc_col,
                 substance_name_col, unit_col,
                 islog_x, islog_y, type) {
  # Checks
  err <- env_lc_V1_2$check_dr_df(df, abs_col, conc_col, substance_name_col)
  if (inherits(err, "errorClass")) {
    return(err)
  }
  substances <- unique(df[, substance_name_col])
  # Data preparation
  temp_conc <- env_lc_V1_2$transform_conc_dr(df[, conc_col])
  if (inherits(temp_conc, "errorClass")) {
    return(temp_conc)
  }
  df[, conc_col] <- temp_conc
  df <- data.frame(
    abs = df[, abs_col],
    conc = df[, conc_col],
    names = df[, substance_name_col],
    unit = df[, unit_col]
  )
  res <- list()
  for (i in seq_along(substances)) {
    df_temp <- df[df$names == substances[i], ]
    df_temp <- df_temp[!sapply(df_temp$conc, is.na), ]
    unit <- unique(df_temp$unit)

    m <- tryCatch(
      {
        m <- env_lc_V1_2$ic_internal(
          df_temp, ic_percentage,
          "abs", "conc",
          substances[i],
          islog_x, islog_y, unit, type
        )
      },
      error = function(err) {
        retval <- errorClass$new(
          paste("A warning occurred: ", conditionMessage(err))
        )
        retval$object <- env_lc_V1_2$drawplot_only_raw_data(
          df_temp, "abs", "conc", substances[i], unit
        )
        return(retval)
      }
    )
    res[[i]] <- m
  }
  return(res)
}
env_lc_V1_2$ic <- ic
