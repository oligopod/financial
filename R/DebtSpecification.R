.debt_specified <- function(object) {
    is.list(object@slopes) && isTRUE(object@slopes[["specified"]])
}

# Construct a baseline from primitives. The LogitDebt solver stores one
# column per product, with the same owner and market order in every column.
.specify_debt <- function(parameters, prices, mcPre, ownerPre,
                          debtPre = numeric(length(prices)),
                          marketID = rep("1", length(prices)), productID,
                          mktSize = rep(1, length(unique(marketID))),
                          labels, control.equ, control.cub) {
    fields <- c("alpha", "meanval", "shareOutParm")
    if (!missing(parameters) && "referencePrices" %in% names(parameters))
        fields <- c(fields, "referencePrices")
    else if (!missing(parameters) && "logOutside" %in% names(parameters))
        fields <- c(fields, "logOutside")
    if (missing(parameters) || !is.list(parameters) || anyDuplicated(names(parameters)) ||
        !setequal(names(parameters), fields))
        stop("Supply parameters with alpha, meanval and shareOutParm.", call. = FALSE)
    n <- length(prices)
    vector_input <- function(x, size, field) {
        if (!is.numeric(x) || !is.null(dim(x)) || length(x) != size || any(!is.finite(x)))
            stop("Supply ", size, " finite numeric values for ", field, ".", call. = FALSE)
        x
    }
    marketID <- as.character(.debt_row_id(marketID, n, "marketID"))
    markets <- sort(unique(marketID))
    k <- length(markets)
    ownerPre <- as.character(.debt_row_id(ownerPre, n, "ownerPre"))
    if (missing(productID)) {
        if (k > 1L) stop("Supply productID for multiple markets.")
        productID <- as.character(seq_len(n))
    }
    productID <- as.character(.debt_row_id(productID, n, "productID"))
    .debt_check_grid(productID, marketID, ownerPre)

    alpha <- vector_input(parameters$alpha, k, "alpha")
    if (!is.null(names(alpha))) {
        if (!setequal(names(alpha), markets)) stop("Name alpha by marketID.")
        alpha <- unname(alpha[markets])
    }
    size <- .debt_market_size(mktSize, markets)
    shape <- vector_input(parameters$shareOutParm, 2L, "shareOutParm")
    if (any(alpha >= 0)) stop("Each alpha must be negative.")
    if (any(shape <= 0)) stop("shareOutParm must be positive.")

    i <- order(ownerPre, productID, marketID)
    start <- unname(vector_input(prices, n, "prices")[i])
    cost <- unname(vector_input(mcPre, n, "mcPre")[i])
    debt <- unname(vector_input(debtPre, n, "debtPre")[i])
    meanval <- unname(vector_input(parameters$meanval, n, "meanval")[i])
    if (any(start <= 0) || any(cost < 0) || any(debt < 0))
        stop("Use positive prices and nonnegative mcPre and debtPre.")
    if (any(start < cost)) stop("Starting prices must cover mcPre.")
    if (missing(labels)) labels <- paste(ownerPre, productID, marketID, sep = ":")
    labels <- as.character(.debt_row_id(labels, n, "label"))[i]

    # Compute conditional shares and margins at the starting prices.
    # Replace them with their equilibrium values before returning the fit.
    eta <- matrix(meanval + alpha * start, nrow = k)
    if (any(!is.finite(eta))) stop("Non-finite utility at the starting prices.")
    weights <- exp(eta - apply(eta, 1, max))
    model <- new("LogitDebt", prices = start, priceStart = start, pricePre = start,
        shares = c(weights / rowSums(weights)), margins = (start - cost) / start,
        marketID = marketID[i], productID = productID[i], labels = labels,
        ownerPre = ownerPre[i], ownerPost = ownerPre[i], subset = rep(TRUE, n),
        mcPre = cost, mcPost = cost, mcDelta = numeric(n),
        debtPre = debt, debtPost = debt, mktSize = size, shareOutParm = unname(shape),
        slopes = list(alpha = alpha, meanval = meanval, specified = TRUE),
        parmsStart = c(alpha, shape))
    if ("logOutside" %in% fields)
        model@slopes$logOutside <- .market_vector(parameters$logOutside,k,"logOutside",-Inf)
    if ("referencePrices" %in% fields)
        model@slopes$referencePrices <- .market_vector(parameters$referencePrices,
            n, "referencePrices", strict = TRUE)[i]
    if (!missing(control.equ)) model@control.equ <- control.equ
    if (!missing(control.cub)) model@control.cub <- control.cub

    # Keep the fitted baseline as the reference for every subsequent shock.
    p <- calcPrices(model, pre = TRUE)
    model@pricePre <- model@pricePost <- model@priceStart <- model@prices <- p
    model@shares <- calcShares(model, insideOnly = TRUE)
    model@margins <- (p - cost) / p
    validObject(model)
    fit <- .wrap_debt(model)
    fit@diagnostics$input_reordered <- is.unsorted(i)
    fit@diagnostics$route <- "specify"
    fit@observed <- list(ownerPre = model@ownerPre, debtPre = debt,
                         marketID = model@marketID, labels = labels)
    fit
}
