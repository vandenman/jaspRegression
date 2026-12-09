.basPredictionModel <- function(model, dataset, options) {
  logistic <- inherits(model, "basglm")
  # Older JASP states discarded the unit weights for unweighted fits.
  if (logistic && is.null(model[["weights"]]))
    model$weights <- rep(1, nrow(model$X))

  # Older BAS can lose all posterior mass when filtering logistic interaction models.
  # Its heredity filter also stores probabilities renormalized over the retained models.
  if (logistic && (!all(is.finite(model$postprobs)) || !any(model$postprobs > 0)) &&
      length(model$postprobs.RN) == length(model$which) &&
      all(is.finite(model$postprobs.RN)) && any(model$postprobs.RN > 0)) {
    model$postprobs <- model$postprobs.RN
    model$probne0 <- model$probne0.RN
  }

  summaryType <- options$summaryType
  mostComplex <- NULL
  if (identical(summaryType, "complex")) {
    mostComplex <- which.max(lengths(model$which))
    model$postprobs <- as.numeric(seq_along(model$which) == mostComplex)
    # Newer BAS versions can use separate model-averaging weights.
    if (!is.null(model$postprobs.bma))
      model$postprobs.bma <- model$postprobs
  } else if (identical(summaryType, "median")) {
    if (logistic) {
      # We do this for the same reason we need .bayesianLogisticRegOverwritecoefBas some weird lazy evaluation issues in R.
      # See also https://github.com/merliseclyde/BAS/issues/56, once that is fixed we can probably remove this
      model <- .bayesianLogisticRegRefitMedianModel(model, dataset, options, model$weights)
    } else {
      # BAS refits MPM models through lazily evaluated calls that are unreliable
      # outside the environment where the original model was fitted.
      model <- .basregRefitMedianModel(model, dataset, options, model[["weights"]])
    }
  }

  estimator <- switch(summaryType, best = "HPM", median = "HPM", complex = "HPM", "BMA")
  list(model = model, estimator = estimator, mostComplex = mostComplex)
}

.basPredictionsTable <- function(container, model, dataset, options, position) {
  if (!isTRUE(options$predictionsTable) || !is.null(container[["predictionsTable"]]) ||
      is.null(model) || container$getError())
    return()

  table <- createJaspTable(gettext("Predictions"))
  table$position <- position
  table$dependOn(c("predictionsTable", "predictionInterval", "predictionProbabilityInterval",
                   "predictionIntervalLevel", "summaryType", "numericalAccuracy", "setSeed", "seed"))

  logistic <- inherits(model, "basglm")
  selected <- .basPredictionModel(model, dataset, options)
  caseNumbers <- rownames(model$model)
  predictionArgs <- list(object = selected$model, estimator = selected$estimator, type = "response")

  basWithWeightedSEs <- utils::packageVersion("BAS") >= "2.1.0"
  basWithBinaryPrediction <- logistic &&
    "weights" %in% names(formals(utils::getS3method("predict", "basglm")))
  wantPredictionInterval <- isTRUE(options$predictionInterval)
  wantProbabilityInterval <- logistic && isTRUE(options$predictionProbabilityInterval)
  predictionInterval <- wantPredictionInterval &&
    (basWithBinaryPrediction || (!logistic && (basWithWeightedSEs || !isTRUE(options$weights != ""))))
  probabilityInterval <- wantProbabilityInterval && basWithWeightedSEs

  if (basWithBinaryPrediction) {
    # Predict a single Bernoulli outcome using the weights from fitting only for inference.
    predictionArgs$weights <- rep(1, length(caseNumbers))
  }
  pred <- NULL
  if (predictionInterval || probabilityInterval)
    pred <- tryCatch(do.call(stats::predict, c(predictionArgs, list(se.fit = TRUE))), error = function(e) NULL)

  fit <- if (is.null(pred)) do.call(stats::predict, predictionArgs)$fit else pred$fit
  values <- list(case = caseNumbers, prediction = as.numeric(fit))
  table$addColumnInfo(name = "case", title = gettext("Case Number"), type = "string")
  if (logistic) {
    outcomes <- levels(stats::model.response(model$model))
    if (is.null(outcomes))
      outcomes <- c("0", "1")
    title <- gettextf("P(%s = %s)", options$dependent, outcomes[2L])
  } else {
    title <- gettext("Predicted Value")
  }
  table$addColumnInfo(name = "prediction", title = title, type = "number")

  modelNote <- switch(options$summaryType,
    best = gettext("Predictions use the highest posterior probability model."),
    median = gettext("Predictions use the median probability model."),
    complex = gettext("Predictions use the most complex model sampled."),
    gettext("Predictions are averaged over the fitted models.")
  )
  table$addFootnote(modelNote)
  if (!is.null(selected$mostComplex)) {
    included <- model$which[[selected$mostComplex]]
    if (length(included) == 1L)
      table$addFootnote(gettext("The selected model contains only the intercept."))
    else if (length(included) < model$n.vars)
      table$addFootnote(gettextf("The selected model includes %s.", paste(model$namesx[included[included != 0] + 1L], collapse = ", ")))
  }

  level <- format(100 * options$predictionIntervalLevel, digits = 4)
  if (wantProbabilityInterval) {
    bounds <- if (probabilityInterval) .basPredictionBounds(pred, "mean", options) else NULL
    if (!probabilityInterval) {
      table$addFootnote(gettext("Credible intervals for the response probability require BAS 2.1.0 or later."))
    } else if (is.null(bounds)) {
      table$addFootnote(gettext("Credible intervals for the response probability could not be calculated."))
    } else {
      intervalTitle <- gettextf("%s%% Credible Interval for the Response Probability", level)
      table$addColumnInfo(name = "probabilityLower", title = gettext("Lower"), type = "number", overtitle = intervalTitle)
      table$addColumnInfo(name = "probabilityUpper", title = gettext("Upper"), type = "number", overtitle = intervalTitle)
      values$probabilityLower <- bounds[, 1L]
      values$probabilityUpper <- bounds[, 2L]
    }
  }
  if (wantPredictionInterval) {
    bounds <- if (predictionInterval) .basPredictionBounds(pred, "pred", options, !logistic) else NULL
    if (!predictionInterval) {
      table$addFootnote(if (logistic)
        gettext("Prediction sets for binary outcomes require a newer version of BAS.") else
        gettext("Prediction intervals for weighted linear regression require BAS 2.1.0 or later."))
    } else if (is.null(bounds)) {
      table$addFootnote(gettext("Prediction intervals could not be calculated."))
    } else if (logistic) {
      table$addColumnInfo(name = "predictionSet", title = gettextf("%s%% Prediction Set", level), type = "string")
      values$predictionSet <- ifelse(bounds[, 1L] == bounds[, 2L], outcomes[bounds[, 1L] + 1L],
                                     gettextf("%s or %s", outcomes[1L], outcomes[2L]))
    } else {
      intervalTitle <- gettextf("%s%% Prediction Interval", level)
      table$addColumnInfo(name = "predictionLower", title = gettext("Lower"), type = "number", overtitle = intervalTitle)
      table$addColumnInfo(name = "predictionUpper", title = gettext("Upper"), type = "number", overtitle = intervalTitle)
      values$predictionLower <- bounds[, 1L]
      values$predictionUpper <- bounds[, 2L]
      if (isTRUE(options$weights != ""))
        table$addFootnote(gettext("Prediction intervals are for a future observation with weight one."))
    }
  }

  table$setData(values)
  container[["predictionsTable"]] <- table
}

.basPredictionBounds <- function(pred, parm, options, linear = FALSE) {
  if (is.null(pred))
    return(NULL)

  args <- list(object = pred, parm = parm, level = options$predictionIntervalLevel)
  n <- length(pred$fit)
  batchSize <- n
  if (linear && "interval" %in% names(formals(utils::getS3method("confint", "pred.bas")))) {
    args$interval <- "HPD"
  } else {
    .setSeedJASP(options)
    args$nsim <- options$numericalAccuracy
    # BAS allocates several matrices with one entry per draw and prediction case.
    if (!linear || pred$estimator == "BMA")
      batchSize <- max(1L, floor(1e6 / args$nsim))
  }

  bounds <- matrix(NA_real_, nrow = n, ncol = 2L)
  for (start in seq.int(1L, n, by = batchSize)) {
    rows <- seq.int(start, min(start + batchSize - 1L, n))
    if (batchSize < n) {
      args$object <- .basPredictionCases(pred, rows)
      if (!is.null(pred$link))
        args$object$link <- .basPredictionCases(pred$link, rows)
    }
    interval <- tryCatch(do.call(stats::confint, args), error = function(e) NULL)
    if (is.null(interval))
      return(NULL)
    bounds[rows, ] <- interval[, 1:2, drop = FALSE]
  }
  bounds
}

.basPredictionCases <- function(pred, rows) {
  for (field in intersect(c("fit", "Ypred", "se.fit", "se.pred", "weights"), names(pred))) {
    x <- pred[[field]]
    if (!is.null(x))
      pred[[field]] <- if (is.matrix(x)) x[, rows, drop = FALSE] else x[rows]
  }
  pred
}
