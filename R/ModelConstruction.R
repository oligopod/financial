# Financial models use the shared construction generics with a local registry.
supportedModels <- function() {
    debt <- expand.grid(demand = c("logit", "ces"),
        conduct = c("bertrand", "cournot", "moncom", "auction2nd", "bargaining"),
        stringsAsFactors = FALSE)
    is_debt <- c(rep(TRUE,nrow(debt)), FALSE)
    data.frame(
        family = c(rep("debt", nrow(debt)), "bank"),
        demand = c(debt$demand, "loan-deposit"),
        conduct = c(debt$conduct, "nash-in-rates"),
        variant = c(rep("limited-liability", nrow(debt)), "liquidity"),
        class = c(rep("DebtFit", nrow(debt)), "BankFit"),
        calibrator = c("debt_fit", rep("calibrate_model", nrow(debt) - 1L), NA_character_),
        calibrate = is_debt, specify = TRUE, simulate = TRUE,
        observed_synthetic = is_debt, path = is_debt, ownership = TRUE,
        costs = is_debt, entry = is_debt, exit = is_debt, quality = is_debt,
        tariff = FALSE, quota = FALSE, welfare = is_debt,
        validation = c(unname(c(bertrand = "price FOCs", moncom = "atomistic FOCs",
            cournot = "quantity FOCs", auction2nd = "payment identity",
            bargaining = "bargaining equations")[debt$conduct]), "projected rate FOCs"),
        full_check = "none"
    )
}

model_spec <- function(family, demand = "logit", conduct = "bertrand") {
    models <- supportedModels()
    scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
    if (!scalar(family) || !family %in% models$family)
        stop("Choose one financial family, 'debt' or 'bank'.", call. = FALSE)
    if (family == "bank") {
        if (missing(demand)) demand <- "loan-deposit"
        if (missing(conduct)) conduct <- "nash-in-rates"
    }
    if (!scalar(demand) || !scalar(conduct)) stop("Supply one demand and conduct.")
    row <- models[models$family == family & models$demand == demand &
                  models$conduct == conduct, c("family", "demand", "conduct", "variant")]
    if (!nrow(row)) stop("Unsupported financial model. See financial::supportedModels().")
    structure(as.list(row), class = "financial_model_spec")
}

.is_debt_market <- function(spec) {
    identical(spec$family, "debt") && identical(spec, model_spec("debt", spec$demand, spec$conduct)) &&
        !identical(spec, model_spec("debt"))
}

.calibration_inputs <- function(fun, args) {
    call <- as.call(c(list(quote(calibrate)),args))
    as.list(match.call(fun,call))[-1L]
}

calibrate_model.financial_model_spec <- function(spec, ...) {
    args <- list(...)
    if (.is_debt_market(spec)) {
        fit <- .calibrate_market(spec,...)
        fit@diagnostics$calibration_args <- .calibration_inputs(.calibrate_market,
            c(list(spec=spec),args))
        return(fit)
    }
    if (!identical(spec, model_spec("debt")))
        stop("Use specify_model() with supplied bank parameters.", call. = FALSE)
    args <- .calibration_inputs(logit.debt,args)
    if ("ownerPost" %in% names(args)) return(debt_fit(...))
    # Recomputing the no-change baseline should follow any updated owners.
    fit <- .debt_baseline(do.call(debt_fit,c(args,list(ownerPost=args[["ownerPre"]]))))
    fit@diagnostics$calibration_args <- c(list(spec=spec),args)
    fit
}

.debt_baseline <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
        if (identical(conditionMessage(w), "'ownerPost' and 'ownerPre' are the same"))
            invokeRestart("muffleWarning")
    })
}

specify_model.financial_model_spec <- function(spec, ...) {
    if (identical(spec, model_spec("debt"))) return(.debt_baseline(.specify_debt(...)))
    if (.is_debt_market(spec)) return(.specify_market(spec, ...))
    if (identical(spec, model_spec("bank"))) return(bank_fit(...))
    stop("Choose a financial model with model_spec().", call. = FALSE)
}

.debt_units <- function(model, pre) {
    if (is(model, "LogitDebt"))
        return(.debt_shares(model, pre, expected_units = TRUE))
    .market_state(model, pre, if (pre) model@pricePre else model@pricePost)$units
}

financial_results <- function(object) {
    if (is(object, "DebtFit")) {
        model <- object@model
        if (!is.null(object@diagnostics$before)) return(.debt_results(object))
        delta <- object@diagnostics$uncertainty_delta
        if (is.null(delta)) delta <- .debt_uncertainty_delta(model)
        out <- list(prices = data.frame(product = model@productID,
                                       pre = model@pricePre, post = model@pricePost),
                    uncertainty_delta = delta)
        out$quantities <- data.frame(product = model@productID, market = model@marketID,
            pre = .debt_units(model, TRUE), post = .debt_units(model, FALSE))
        return(out)
    }
    if (is(object, "BankFit")) {
        d <- object@diagnostics
        return(c(list(status = d$status, failures = d$failures), d$counterfactual))
    }
    stop("Supply a DebtFit or BankFit.", call. = FALSE)
}

.check_rows <- function(stage, check, product, value, tolerance, message = "") {
    if (!is.numeric(tolerance) || length(tolerance) != 1L ||
        !is.finite(tolerance) || tolerance <= 0)
        stop("tolerance must be one positive finite number.", call. = FALSE)
    status <- ifelse(is.finite(value) & abs(value) <= tolerance, "pass", "fail")
    data.frame(stage, check, product, value, tolerance, status, message, row.names = NULL)
}

.finish_checks <- function(rows, level, tolerance) {
    if (level == "full" || is.null(rows)) {
        extra <- if (is.null(rows))
            .check_rows("bank", "rates", NA_character_, NA_real_, tolerance,
                        "Run simulate() before checking bank rates.") else
            .check_rows("full", "curvature", NA_character_, NA_real_, tolerance,
                        "Second-order checks are unavailable for financial models.")
        extra$status <- "unavailable"
        rows <- rbind(rows, extra)
    }
    rows
}

setMethod("checkEquilibrium", "LogitDebt",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        level <- match.arg(level)
        stage <- function(pre) {
            p <- if (pre) object@pricePre else object@pricePost
            mc <- if (pre) object@mcPre else object@mcPost
            residual <- p - mc - calcMargins(object, pre = pre, level = TRUE)
            .check_rows(if (pre) "pre" else "post", "relative price FOC",
                        as.character(object@productID), residual / p, tolerance)
        }
        .finish_checks(rbind(stage(TRUE), stage(FALSE)), level, tolerance)
    })

setMethod("checkEquilibrium", "DebtFit",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        model <- object@model
        if (!is(model, "DebtMarket")) return(checkEquilibrium(model, match.arg(level), tolerance))
        stage <- function(pre) {
            model <- .debt_endpoint(object,pre)
            p <- if (pre) model@pricePre else model@pricePost
            result <- .market_state(model, pre, p)
            .check_rows(if (pre) "pre" else "post", result$check, model@productID,
                        result$residual / p, tolerance)
        }
        .finish_checks(rbind(stage(TRUE), stage(FALSE)), match.arg(level), tolerance)
    })

setMethod("checkEquilibrium", "BankFit",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        level <- match.arg(level)
        d <- object@diagnostics
        tab <- d$counterfactual$draws$diagnostics
        rows <- NULL
        if (NROW(tab))
            rows <- .check_rows(tab$Scenario, tab$Metric, paste("draw", tab$row),
                                tab$Value, tolerance)
        if (NROW(d$failures))
            rows <- rbind(rows, .check_rows("bank", "draw failure",
                          paste("draw", d$failures$row), NA_real_, tolerance,
                          d$failures$message))
        .finish_checks(rows, level, tolerance)
    })
