# The debt wrapper and keyed updates are shared with LogitDebt. Keep the
# additional games out of the Logit hierarchy (in particular CES and bids).
setClass("DebtMarket", slots = c(
    demand = "character", conduct = "character", slopes = "list",
    marketID = "character", productID = "character", labels = "character",
    mktSize = "numeric", shareOutParm = "numeric", power = "numeric",
    ownerPre = "character", ownerPost = "character", debtPre = "numeric",
    debtPost = "numeric", financingPre = "numeric", financingPost = "numeric",
    mcPre = "numeric", mcPost = "numeric", pricePre = "numeric", pricePost = "numeric"))

.market_vector <- function(x, n, field, lower = 0, strict = FALSE) {
    if (!is.numeric(x) || !is.null(dim(x)) || length(x) != n || any(!is.finite(x)) ||
        any(if (strict) x <= lower else x < lower))
        stop("Supply ", n, " finite values ", if (strict) "> " else ">= ", lower,
             " for ", field, ".", call. = FALSE)
    unname(x)
}

.market_inputs <- function(spec, prices, ownerPre, debtPre = numeric(length(prices)),
        marketID = rep("1", length(prices)), productID, labels,
        mktSize = rep(1, length(unique(marketID))), bargpowerPre, financingPre) {
    n <- length(prices)
    if (!n) stop("Supply at least one product.")
    p <- .market_vector(prices, n, "prices", strict = TRUE)
    owner <- as.character(.debt_row_id(ownerPre, n, "ownerPre"))
    market <- as.character(.debt_row_id(marketID, n, "marketID"))
    markets <- sort(unique(market))
    if (length(markets) > 1L && (spec$conduct %in% c("cournot", "auction2nd") ||
        (spec$conduct == "bargaining" && spec$demand == "logit")))
        stop("This debt game requires a single market.")
    if (missing(productID)) {
        if (length(markets) > 1L) stop("Supply productID for multiple markets.")
        productID <- seq_len(n)
    }
    product <- as.character(.debt_row_id(productID, n, "productID"))
    .debt_check_grid(product, market, owner)
    if (missing(labels)) labels <- paste(owner, product, market, sep = ":")
    labels <- as.character(.debt_row_id(labels, n, "label"))
    debt <- .market_vector(debtPre, n, "debtPre")
    if (!missing(bargpowerPre) && spec$conduct != "bargaining")
        stop("bargpowerPre requires bargaining.")
    if (missing(bargpowerPre)) bargpowerPre <- rep(if (spec$conduct == "bargaining") .5 else 0, n)
    power <- .market_vector(bargpowerPre, n, "bargpowerPre")
    if (any(power >= 1)) stop("Buyer powers must be below one.")
    if (!missing(financingPre) && spec$conduct != "auction2nd")
        stop("financingPre requires auction2nd.")
    if (missing(financingPre)) financingPre <- numeric(n)
    financing <- .market_vector(financingPre, n, "financingPre")
    i <- order(owner, product, market)
    model <- new("DebtMarket", demand = spec$demand, conduct = spec$conduct,
        pricePre = p[i], pricePost = p[i], ownerPre = owner[i], ownerPost = owner[i],
        productID = product[i], marketID = market[i], labels = labels[i],
        mktSize = .debt_market_size(mktSize, markets), power = power[i],
        debtPre = debt[i], debtPost = debt[i], financingPre = financing[i],
        financingPost = financing[i])
    list(model = model, i = i)
}

.market_fit <- function(model, route, observed = list()) {
    pars <- c(model@slopes, list(shareOutParm = model@shareOutParm))
    if (!is.null(pars$referencePrices))
        pars <- pars[c(if (model@demand == "ces") "gamma" else "alpha",
                       "meanval", "shareOutParm", "referencePrices")]
    spec <- list(family = "debt", demand = model@demand, conduct = model@conduct)
    new("DebtFit", spec = spec, model = model, parameters = pars,
        observed = c(observed, list(ownerPre = model@ownerPre, debtPre = model@debtPre,
            marketID = model@marketID, labels = model@labels)),
        diagnostics = list(status = "completed", model_class = "DebtMarket", route = route,
            uncertainty_delta = .debt_uncertainty_delta(model)))
}

.specify_market <- function(spec, parameters, prices, mcPre, ownerPre, ...) {
    input <- .market_inputs(spec, prices, ownerPre, ...)
    m <- input$model
    n <- length(prices)
    ces <- m@demand == "ces"
    key <- if (ces) "gamma" else "alpha"
    fields <- c(key, "meanval", "shareOutParm")
    if (!missing(parameters) && "referencePrices" %in% names(parameters))
        fields <- c(fields, "referencePrices")
    else if (!missing(parameters) && "logOutside" %in% names(parameters))
        fields <- c(fields, "logOutside")
    if (missing(parameters) || !is.list(parameters) || anyDuplicated(names(parameters)) ||
        !setequal(names(parameters), fields))
        stop("Supply parameters with ", key, ", meanval and shareOutParm.")
    m@shareOutParm <- .market_vector(parameters$shareOutParm, 2, "shareOutParm", strict = TRUE)
    k <- length(m@mktSize)
    slope <- parameters[[key]]
    if (!is.null(names(slope))) {
        markets <- unique(m@marketID)
        if (length(slope) != k || !setequal(names(slope), markets)) stop("Name slopes by marketID.")
        slope <- slope[markets]
    }
    slope <- .market_vector(slope, k, key, if (ces) 1 else -Inf, TRUE)
    if (!ces && any(slope >= 0)) stop("Each alpha must be negative.")
    v <- .market_vector(parameters$meanval, n, "meanval", if (ces) 0 else -Inf, TRUE)
    m@slopes <- list(meanval = v[input$i])
    m@slopes[[key]] <- slope
    if ("logOutside" %in% fields)
        m@slopes$logOutside <- .market_vector(parameters$logOutside,k,"logOutside",-Inf)
    if ("referencePrices" %in% fields)
        m@slopes$referencePrices <- .market_vector(parameters$referencePrices,
            n, "referencePrices", strict = TRUE)[input$i]
    m@mcPre <- m@mcPost <- .market_vector(mcPre, n, "mcPre")[input$i]
    if (ces && any(m@mcPre + m@financingPre <= 0)) stop("CES requires positive effective costs.")
    m@pricePre <- m@pricePost <- .market_solve(m, TRUE)
    fit <- .market_fit(m, "specify")
    fit@diagnostics$input_reordered <- is.unsorted(input$i)
    fit
}

.simulate_market <- function(object, model, financingPost) {
    if (!is.null(financingPost)) {
        if (model@conduct != "auction2nd") stop("financingPost requires auction2nd.")
        model@financingPost <- .market_vector(financingPost, length(model@pricePre), "financingPost")
    }
    if (model@demand == "ces" && any(model@mcPost + model@financingPost <= 0))
        stop("CES requires positive effective costs.")
    model@pricePost <- .market_solve(model, FALSE)
    object@model <- model
    object@diagnostics$route <- "simulate"
    object@diagnostics$uncertainty_delta <- .debt_uncertainty_delta(model)
    object
}

# Require a verified root, even if the solver reports convergence. Reject
# infeasible trial points during backtracking, never at the returned root.
.market_root <- function(start, fn) {
    initial <- fn(start)
    if (all(is.finite(initial)) && max(abs(initial)) < 1e-10) return(start)
    trial <- function(x) tryCatch(fn(x),
        financial_zero_survival = function(e) rep(NaN, length(x)),
        financial_equilibrium_failure = function(e) rep(NaN, length(x)))
    ans <- nleqslv::nleqslv(start, trial, method = "Newton",
        control = list(ftol = 1e-10, maxit = 150, stepmax = 2))
    error <- fn(ans$x)
    if (any(!is.finite(error)) || max(abs(error)) > 1e-7)
        .debt_stop("equilibrium_failure", paste("Could not verify debt equations.", ans$message))
    ans$x
}

.market_solve <- function(m, pre) {
    start <- m@pricePre
    if (m@conduct == "moncom") {
        start <- if (m@demand == "logit") m@mcPre - 1 / m@slopes$alpha else
            m@mcPre / (1 - 1 / m@slopes$gamma)
    }
    fn <- function(x) {
        p <- start * exp(x)
        .market_state(m, pre, p)$residual / p
    }
    # A larger face can eliminate solvent states at the old prices. A
    # common CES price increase leaves conditional expenditure shares fixed.
    if (m@demand == "ces" && m@conduct %in% c("bertrand", "bargaining", "cournot")) {
        for (i in 1:12) {
            feasible <- tryCatch({ fn(numeric(length(start))); TRUE },
                financial_zero_survival = function(e) FALSE)
            if (feasible) break
            start <- 1.25 * start
        }
    }
    p <- start * exp(.market_root(numeric(length(start)), fn))
    stats::setNames(p, m@labels)
}

setMethod("calcPrices", "DebtMarket", function(object, pre = TRUE, isMax = FALSE) {
    if (isMax) stop("Curvature checks are unavailable for this debt model.")
    if (pre) object@pricePre else object@pricePost
})

setMethod("calcMC", "DebtMarket", function(object, pre = TRUE) {
    cost <- if (pre) object@mcPre + object@financingPre else object@mcPost + object@financingPost
    stats::setNames(cost, object@labels)
})

setMethod("calcMargins", "DebtMarket", function(object, pre = TRUE, level = FALSE) {
    p <- calcPrices(object, pre)
    d <- p - calcMC(object, pre)
    if (level) d else d / p
})

setMethod("calcShares", "DebtMarket", function(object, pre = TRUE, revenue = FALSE,
                                               insideOnly = FALSE, outSideOnly = FALSE) {
    p <- calcPrices(object, pre)
    st <- .market_state(object, pre, p)
    if (object@demand == "logit" && object@conduct == "bertrand") {
        # Match LogitDebt's survival-weighted pricing shares, including
        # after a change in the active row set. Sales use calcQuantities().
        rownames(st$outside) <- as.character(seq_along(object@mktSize))
        if (outSideOnly) return(st$outside)
        s <- .market_index(object,p)$s
        owner <- if (pre) object@ownerPre else object@ownerPost
        if (insideOnly) return(stats::setNames(s,object@labels))
        i <- cbind(match(object@marketID,unique(object@marketID)),
                   match(owner,colnames(st$outside)))
        s <- s * (1-st$outside[i])
        if (revenue) {
            outside <- object@slopes$priceOutside
            if (is.null(outside)) outside <- 0
            s <- p*s/sum(p*s,outside*(1-sum(s)),na.rm=TRUE)
        }
        return(stats::setNames(s,object@labels))
    }
    if (outSideOnly) return(st$outside)
    s <- if (revenue) st$revenue else st$units
    if (insideOnly || (revenue != (object@demand == "ces"))) {
        s <- s / stats::ave(s, object@marketID, FUN = sum)
    } else {
        s <- s / object@mktSize
    }
    stats::setNames(s, object@labels)
})

# Prices and inside shares fix relative qualities conditional on the slope,
# except in CES auctions where state prices vary. Match the mean reported
# proportional margin per market and all product equations simultaneously.
.calibrate_market <- function(spec, prices, shares, margins, ownerPre,
                              shareOutParm, density = "beta", ...,
                              ownerPost = NULL, debtPost = NULL, financingPost = NULL) {
    input <- .market_inputs(spec, prices, ownerPre, ...)
    m <- input$model
    if (identical(density, "uniform")) {
        if (!missing(shareOutParm) && !isTRUE(all.equal(as.numeric(shareOutParm), c(1, 1))))
            stop("Uniform density requires shareOutParm = c(1, 1).")
        shareOutParm <- c(1, 1)
    } else if (!identical(density, "beta") || missing(shareOutParm)) {
        stop("Supply fixed shareOutParm or density = 'uniform' for this model.")
    }
    m@shareOutParm <- .market_vector(shareOutParm, 2, "shareOutParm", strict = TRUE)
    n <- length(prices)
    k <- length(m@mktSize)
    p <- m@pricePre
    s <- .market_vector(shares, n, "shares", strict = TRUE)[input$i]
    if (max(abs(rowSums(matrix(s, k)) - 1)) > 1e-7) stop("Inside shares must sum to one per market.")
    quantity <- m@conduct == "cournot"
    if (!is.numeric(margins) || !is.null(dim(margins)) || length(margins) != n ||
        any(is.nan(margins) | is.infinite(margins)) || any(margins >= 1, na.rm = TRUE) ||
        (!quantity && any(margins <= 0, na.rm = TRUE)))
        stop("Supply proportional margins below one or NA. Only Cournot permits nonpositive margins.")
    margin <- margins[input$i]
    average <- function(x) rowMeans(matrix(x, k), na.rm = TRUE)
    observed <- average(margin)
    if (anyNA(observed)) stop("Supply a margin in each market.")
    ces <- m@demand == "ces"
    auction <- m@conduct == "auction2nd"
    start <- if (quantity) {
        if (ces) 3 else 4 / mean(p)
    } else if (ces) pmax(.1, average(1 - m@power) / observed - 1) else
        average(1 - m@power) / average(margin * p)
    if (ces && auction) start <- pmax(.1, average(s) * (1 - m@shareOutParm[1] / sum(m@shareOutParm)) / observed)
    initial <- margin
    fill <- rep_len(observed, n)
    initial[is.na(initial)] <- fill[is.na(initial)]
    # Expected market-clearing prices can fall below cost in quantity games.
    terms <- if (quantity) log1p(-initial) else stats::qlogis(initial)
    theta <- c(log(start), terms, if (ces && auction) numeric(n - 1L))
    equations <- function(x, result = FALSE) {
        slope <- exp(x[seq_len(k)])
        terms <- x[k + seq_len(n)]
        implied <- if (quantity) -expm1(terms) else stats::plogis(terms)
        cost <- p * (1 - implied)
        m@mcPre <- m@mcPost <- cost - m@financingPre
        if (ces) {
            m@slopes <- list(gamma = 1 + slope, meanval = s * p^slope)
            if (auction) m@slopes$meanval <- m@slopes$meanval * exp(c(0, x[-seq_len(n+k)]))
        } else {
            m@slopes <- list(alpha = -slope, meanval = log(s) + slope * (if (auction) cost else p))
        }
        if (result) return(m)
        state <- .market_state(m, TRUE, p)
        errors <- c(state$residual / p, average(implied - margin))
        if (ces && auction) {
            predicted <- state$revenue / sum(state$revenue)
            errors <- c(errors, log(predicted[-1L] / s[-1L]))
        }
        errors
    }
    sol <- .market_root(unname(theta), equations)
    m <- equations(sol, TRUE)
    if (any(m@mcPre < 0)) stop("Financing exceeds effective marginal cost.")
    names(m@pricePre) <- names(m@pricePost) <- m@labels
    fit <- .market_fit(m, "calibrate", list(prices = p, shares = s, margins = margin))
    fit@diagnostics$input_reordered <- is.unsorted(input$i)
    fit@diagnostics$margin_residual <- unname(calcMargins(fit)) - margin
    if (!is.null(ownerPost) || !is.null(debtPost) || !is.null(financingPost)) {
        # Constructor vectors follow the original data, like ownerPre.
        ordered <- function(x, field) {
            if (is.null(x)) return(NULL)
            if (length(x) != n || !is.atomic(x) || !is.null(dim(x)))
                stop("Supply one ", field, " per input row.")
            unname(x[input$i])
        }
        fit <- simulate(fit, fitted_order = TRUE, ownerPost = ordered(ownerPost, "ownerPost"),
            debtPost = ordered(debtPost, "debtPost"),
            financingPost = ordered(financingPost, "financingPost"))
    }
    fit
}
