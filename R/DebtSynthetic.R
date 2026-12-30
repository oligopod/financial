# Draw once, before selecting any conduct. In particular a rejected
# equilibrium must never cause a private redraw for just that model.
synthetic_market <- function(demand = "logit", supply = "bertrand",
        mode = c("primitives", "observed"), ..., conduct, market = NULL,
        seed = NULL, shareOutParm = c(4, 6), mktSize = NULL,
        debtPre = NULL, debt_fraction = .1, parameters = NULL,
        bargpowerPre = NULL, financingPre = NULL) {
    if (!missing(conduct)) {
        if (!missing(supply) && !identical(supply, conduct))
            stop("Use the same models for supply and conduct.")
        supply <- conduct
    }
    mode <- match.arg(mode)
    registry <- supportedModels()
    debt <- registry[registry$family == "debt", ]
    choices <- function(x, valid, field) {
        if (identical(x, "all")) return(unique(valid))
        if (!is.character(x) || !length(x) || !is.null(dim(x)) ||
            anyDuplicated(x) || any(!x %in% valid))
            stop("Choose distinct supported debt models for ", field, ".")
        unname(x)
    }
    demand <- choices(demand, debt$demand, "demand")
    supply <- choices(supply, debt$conduct, "conduct")
    if (!is.null(parameters) && (mode == "observed" || length(demand) > 1L))
        stop("Supply parameters only for one demand system in primitives mode.")
    if (!is.null(debtPre) && !missing(debt_fraction))
        stop("Supply debtPre or debt_fraction, not both.")
    if (!is.null(bargpowerPre) && !"bargaining" %in% supply)
        stop("bargpowerPre requires bargaining.")
    if (!is.null(financingPre) && !"auction2nd" %in% supply)
        stop("financingPre requires auction2nd.")
    if (is.list(parameters) && "shareOutParm" %in% names(parameters)) {
        if (!missing(shareOutParm)) stop("Supply shareOutParm only once.")
        shareOutParm <- parameters[["shareOutParm"]]
        parameters$shareOutParm <- NULL
        if (!length(parameters)) parameters <- NULL
    }
    shape <- .market_vector(shareOutParm, 2, "shareOutParm", strict = TRUE)
    if (!is.null(mktSize)) mktSize <- .market_vector(mktSize, 1, "mktSize", strict = TRUE)
    design <- .debt_design(market, seed, list(...))
    n <- length(design$shares)
    if (!is.null(debtPre)) debtPre <- .market_vector(debtPre, n, "debtPre")
    fraction <- .market_vector(debt_fraction, 1, "debt_fraction")
    if (!is.null(bargpowerPre)) {
        bargpowerPre <- .market_vector(bargpowerPre, n, "bargpowerPre")
        if (any(bargpowerPre >= 1)) stop("Buyer powers must be below one.")
    }
    if (!is.null(financingPre))
        financingPre <- .market_vector(financingPre, n, "financingPre")

    cases <- expand.grid(conduct = supply, demand = demand, stringsAsFactors = FALSE)
    keys <- paste(cases$demand, cases$conduct, sep = "::")
    fits <- lapply(seq_len(nrow(cases)), function(i) {
        spec <- model_spec("debt", cases$demand[i], cases$conduct[i])
        reject <- function(e) {
            message <- paste0(keys[i], " at seed ", design$design$seed, ": ", conditionMessage(e))
            stop(errorCondition(message, class = c("antitrust_market_rejection", class(e)[1L]),
                                seed = design$design$seed, model = keys[i]))
        }
        tryCatch(.realize_debt_design(design, spec, mode, shape, mktSize, debtPre,
            fraction, parameters, bargpowerPre, financingPre),
            financial_zero_survival = reject, financial_equilibrium_failure = reject,
            financial_integration_failure = reject)
    })
    if (length(fits) == 1L) fits[[1L]] else stats::setNames(fits, keys)
}

.debt_design <- function(market, seed, args) {
    if (is.null(market)) {
        allowed <- c("n_firms", "n_products", "dirichlet_alpha", "outside_beta",
            "shares", "costs", "cost_rule", "cost_level", "cost_range",
            "reference_margin", "margin_range")
        if (length(args) && (is.null(names(args)) || anyDuplicated(names(args)) ||
            !all(names(args) %in% allowed))) stop("Supply named fake_market design inputs.")
        if (is.null(args$margin_range)) args$margin_range <- c(.12, .28)
        market <- do.call(antitrust::fake_market, c(list(mode = "observed", seed = seed), args))
    } else if (length(args) || !is.null(seed)) {
        stop("A supplied market cannot be combined with a seed or other design inputs.")
    }
    if (!antitrust::is_SyntheticMarket(market) || !identical(market$design$mode, "observed") ||
        !identical(market$diagnostics$equilibrium_status, "design-only") ||
        !isTRUE(market$observed$passive_outside_share == 0))
        stop("Supply an unsolved observed antitrust::fake_market() design without a passive share.")
    n <- nrow(market$products)
    owner <- market$products$firm_id
    ref <- market$reference_product
    .market_vector(market$costs, n, "costs", strict = TRUE)
    .market_vector(market$shares, n, "shares", strict = TRUE)
    margin <- .market_vector(market$observed$reference_margin, 1, "reference_margin", strict = TRUE)
    if (margin >= 1 || abs(sum(market$shares) - 1) > 1e-10 ||
        !isTRUE(ref == n) || !identical(market$products$product_id, seq_len(n)) ||
        anyNA(owner) || sum(owner == owner[ref]) != 1L ||
        !identical(unname(market$ownership), outer(owner, owner, "==") * 1) ||
        !identical(unname(market$costs), market$products$cost) ||
        !identical(unname(market$shares), market$products$product_share))
        stop("Inconsistent synthetic market design, ownership or reference product.")
    market
}

.realize_debt_design <- function(design, spec, mode, shape, size, debt, fraction,
                                 parameters, power, financing) {
    ref <- design$reference_product
    s <- design$shares
    c0 <- design$costs
    margin <- design$observed$reference_margin
    p0 <- c0 / (1 - margin)
    ces <- spec$demand == "ces"
    # Size is potential units in Logit, expenditure in CES. The default
    # represents the same reference-price budget in both demand systems.
    if (is.null(size)) size <- if (ces) p0[ref] else 1
    budget <- if (ces) size else size * p0[ref]
    if (is.null(debt)) debt <- fraction * margin * budget * s
    args <- list(ownerPre = design$products$firm_id, productID = design$products$product_id,
        mcPre = c0, debtPre = debt, mktSize = size)
    if (spec$conduct == "bargaining") args$bargpowerPre <- power
    if (spec$conduct == "auction2nd") args$financingPre <- financing
    if (mode == "primitives") {
        key <- if (ces) "gamma" else "alpha"
        if (!is.null(parameters) && (!is.list(parameters) || is.null(names(parameters)) ||
            anyDuplicated(names(parameters)) || !all(names(parameters) %in% c(key, "meanval"))))
            stop("Supply a list containing ", key, " and/or meanval.")
        slope <- parameters[[key]]
        if (is.null(slope)) slope <- if (ces) 1/margin else -1/(margin * p0[ref])
        slope <- .market_vector(slope, 1, key, if (ces) 1 else -Inf, TRUE)
        if (!ces && slope >= 0) stop("alpha must be negative.")
        v <- parameters[["meanval"]]
        if (is.null(v)) v <- if (ces) s * (p0 / p0[ref])^(slope - 1) else
            log(s) - slope * (p0 - p0[ref])
        pars <- list(meanval = v, shareOutParm = shape, referencePrices = p0)
        pars[[key]] <- slope
        args$parameters <- pars
        args$prices <- p0
    } else {
        solution <- .observed_debt_design(args, spec, s, margin, shape)
        args$prices <- solution$prices
        args$parameters <- solution$parameters
    }
    fit <- do.call(specify_model, c(list(spec = spec), args))
    checks <- checkEquilibrium(fit)
    if (any(checks$status != "pass"))
        .debt_stop("equilibrium_failure", "Unverified synthetic equilibrium.")
    rows <- match(as.character(args$productID), fit@model@productID)
    realized <- unname(calcShares(fit, insideOnly = TRUE, revenue = ces))[rows]
    realized_margin <- unname(calcMargins(fit))[rows[ref]]
    if (mode == "observed" && max(abs(c(realized - s, realized_margin - margin))) > 1e-6)
        .debt_stop("equilibrium_failure", "Could not reproduce the shares and reference margin.")
    fit@diagnostics$synthetic <- list(mode = mode, seed = design$design$seed,
        market = design, debtPre = debt, mktSize = size, shareOutParm = shape,
        shares = realized, reference_margin = realized_margin, residual = max(abs(checks$value)))
    fit
}

# Fix the observed reference price at effective cost / (1 - margin).
# Recover n-1 other prices and one slope from the n conduct equations.
# CES auctions also require n-1 quality ratios to match expected spending.
.observed_debt_design <- function(args, spec, shares, margin, shape) {
    cost <- args$mcPre
    args$mcPre <- NULL
    input <- do.call(.market_inputs, c(list(spec = spec, prices = cost), args))
    m <- input$model
    m@shareOutParm <- shape
    m@mcPre <- m@mcPost <- cost[input$i]
    cost <- unname(calcMC(m))
    s <- shares[input$i]
    n <- length(s)
    ref <- match(n, input$i)
    other <- setdiff(seq_len(n), ref)
    ces <- spec$demand == "ces"
    auction <- spec$conduct == "auction2nd"
    base <- cost / (1 - margin)
    price_scale <- base[ref] * margin
    start <- if (ces) (1 - margin) / margin else 1 / price_scale
    if (ces && spec$conduct == "bargaining" && margin >= 1 - m@power[ref])
        .debt_stop("equilibrium_failure", "Reference margin must be below the seller share.")
    if (spec$conduct == "bargaining")
        start <- if (ces) max(.1, (1 - m@power[ref])/margin - 1) else
            start * (1 - m@power[ref])
    if (ces && auction) start <- s[ref] * shape[2] / sum(shape) / margin
    x0 <- c(log(start), numeric(n - 1L), if (ces && auction) numeric(n - 1L))
    evaluate <- function(x, return_solution = FALSE) {
        slope <- exp(x[1L])
        p <- base
        p[other] <- base[other] * exp(x[seq_len(n - 1L) + 1L])
        if (ces) {
            v <- s * (p / p[ref])^slope
            if (auction) v[other] <- v[other] * exp(x[-seq_len(n)])
            m@slopes <- list(gamma = 1 + slope, meanval = v)
        } else {
            index <- if (auction) cost else p
            m@slopes <- list(alpha = -slope, meanval = log(s) + slope * (index - index[ref]))
        }
        if (return_solution) {
            pars <- m@slopes
            pars$meanval <- pars$meanval[order(input$i)]
            pars$shareOutParm <- shape
            return(list(prices = p[order(input$i)], parameters = pars))
        }
        state <- .market_state(m, TRUE, p)
        residual <- state$residual / p
        if (ces && auction) {
            predicted <- state$revenue / sum(state$revenue)
            residual <- c(residual, log(predicted[other] / s[other]))
        }
        residual
    }
    evaluate(.market_root(x0, evaluate), TRUE)
}
