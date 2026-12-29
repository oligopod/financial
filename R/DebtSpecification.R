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
    if (missing(parameters) || !is.list(parameters) || anyDuplicated(names(parameters)) ||
        !setequal(names(parameters), fields))
        stop("Supply parameters with alpha, meanval and shareOutParm.", call. = FALSE)
    n <- length(prices)
    vector_input <- function(x, size, field) {
        if (!is.numeric(x) || !is.null(dim(x)) || length(x) != size || any(!is.finite(x)))
            stop("Supply ", size, " finite numeric values for ", field, ".", call. = FALSE)
        x
    }
    id <- function(x, field) {
        if (!is.atomic(x) || !is.null(dim(x)) || length(x) != n ||
            anyNA(x) || any(!nzchar(trimws(as.character(x)))))
            stop("Supply one nonblank ", field, " per row.", call. = FALSE)
        as.character(x)
    }
    marketID <- id(marketID, "marketID")
    markets <- sort(unique(marketID))
    k <- length(markets)
    if (!n || n %% k != 0L) stop("Supply a complete product by market grid.")
    ownerPre <- id(ownerPre, "ownerPre")
    if (missing(productID)) {
        if (k > 1L) stop("Supply productID for multiple markets.")
        productID <- as.character(seq_len(n))
    }
    productID <- id(productID, "productID")
    if (anyDuplicated(data.frame(productID, marketID)) ||
        length(unique(productID)) * k != n)
        stop("Supply each productID and marketID pair exactly once.")
    if (any(ownerPre != ownerPre[match(productID, productID)]))
        stop("Each productID must have the same ownerPre in every market.")

    by_market <- function(x, field) {
        x <- vector_input(x, k, field)
        if (!is.null(names(x))) {
            if (!setequal(names(x), markets)) stop("Name ", field, " by marketID.")
            x <- x[markets]
        }
        unname(x)
    }
    alpha <- by_market(parameters$alpha, "alpha")
    size <- by_market(mktSize, "mktSize")
    shape <- vector_input(parameters$shareOutParm, 2L, "shareOutParm")
    if (any(alpha >= 0)) stop("Each alpha must be negative.")
    if (any(size <= 0) || any(shape <= 0)) stop("mktSize and shareOutParm must be positive.")

    i <- order(ownerPre, productID, marketID)
    start <- unname(vector_input(prices, n, "prices")[i])
    cost <- unname(vector_input(mcPre, n, "mcPre")[i])
    debt <- unname(vector_input(debtPre, n, "debtPre")[i])
    meanval <- unname(vector_input(parameters$meanval, n, "meanval")[i])
    if (any(start <= 0) || any(cost < 0) || any(debt < 0))
        stop("Use positive prices and nonnegative mcPre and debtPre.")
    if (any(start < cost)) stop("Starting prices must cover mcPre.")
    if (missing(labels)) labels <- paste(ownerPre, productID, marketID, sep = ":")
    labels <- id(labels, "label")[i]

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
    if (!missing(control.equ)) model@control.equ <- control.equ
    if (!missing(control.cub)) model@control.cub <- control.cub

    # Keep the fitted baseline as the reference for every subsequent shock.
    p <- calcPrices(model, pre = TRUE)
    model@pricePre <- model@pricePost <- model@priceStart <- model@prices <- p
    model@shares <- calcShares(model, insideOnly = TRUE)
    model@margins <- (p - cost) / p
    validObject(model)
    fit <- .wrap_debt(model)
    fit@diagnostics$route <- "specify"
    fit@observed <- list(ownerPre = model@ownerPre, debtPre = debt,
                         marketID = model@marketID, labels = labels)
    fit
}
