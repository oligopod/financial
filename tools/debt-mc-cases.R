# Synthetic merger markets in the style of the debt Monte Carlo design
# (Taragin, Wallace and Watkins). One single-product firm per owner in every
# market; firms 1 and 2 merge. Each firm's payment is the conditional profit
# at a firm-specific break-even outside share drawn from the Beta law.
# Used by tools/make-debt-golden.R and tools/bench-debt-equilibria.R.
debt_mc_case <- function(seed, nMarkets, nFirms, shape = c(1, 1), partial = FALSE, delta = 0) {
    set.seed(seed)
    outPrice <- 100
    outMargin <- outPrice * stats::runif(nMarkets, .1, .9)
    sharesIn <- t(replicate(nMarkets, { g <- stats::rgamma(nFirms, 2.5); g / sum(g) }))
    if (nMarkets == 1L) sharesIn <- matrix(sharesIn, 1L)
    if (partial && nMarkets > 1L) {
        # Party 2 is nominally absent from odd markets, party 1 from even ones.
        fudge <- 1e-3
        odd <- seq_len(nMarkets) %% 2 == 1
        for (who in 2:1) {
            rows <- if (who == 2) odd else !odd
            sharesIn[rows, 3:nFirms] <- sharesIn[rows, 3:nFirms] + (sharesIn[rows, who] - fudge) / (nFirms - 2)
            sharesIn[rows, who] <- fudge
        }
    }
    shareOut <- matrix(stats::rbeta(nMarkets * nFirms, shape[1], shape[2]), nMarkets)
    mc <- (outPrice - outMargin) * matrix(stats::runif(nFirms * nMarkets, .8, 1.2), nMarkets)
    slopes <- -1 / outMargin
    sharesBE <- sharesIn * (1 - shareOut)
    marginsBE <- -1 / (slopes * (1 - sharesBE))
    priceBE <- marginsBE + mc
    debt <- colSums(marginsBE * sharesBE)
    mval <- log(sharesIn) - log(sharesIn[, 1]) - slopes * (priceBE - priceBE[, 1])
    rows <- expand.grid(marketID = as.character(seq_len(nMarkets)),
                        productID = as.character(seq_len(nFirms)), stringsAsFactors = FALSE)
    firm <- as.integer(rows$productID)
    list(seed = seed, shape = shape, partial = partial, delta = delta,
         args = list(parameters = list(alpha = stats::setNames(slopes, as.character(seq_len(nMarkets))),
                                       meanval = as.numeric(mval), shareOutParm = shape),
                     prices = as.numeric(priceBE), mcPre = as.numeric(mc),
                     debtPre = ifelse(rows$marketID == "1", debt[firm], 0),
                     marketID = rows$marketID, productID = rows$productID, ownerPre = rows$productID,
                     mktSize = stats::setNames(rep(1, nMarkets), as.character(seq_len(nMarkets)))),
         updates = data.frame(productID = rows$productID, marketID = rows$marketID,
                              ownerPost = ifelse(firm == 2L, "1", rows$productID),
                              debtPost = ifelse(rows$marketID == "1", debt[firm], 0) * ifelse(firm == 2L, 1 + delta, 1)))
}

debt_mc_solve <- function(case, control.equ = list(NM = FALSE, tol = 1e-9)) {
    fit <- do.call(antitrust::specify_model, c(list(financial::model_spec("debt")), case$args,
                                               list(control.equ = control.equ)))
    post <- antitrust::simulate(fit, updates = case$updates)
    m <- post@model
    key <- paste(m@productID, m@marketID)
    ord <- order(m@productID, m@marketID)
    list(key = key[ord], pricePre = unname(m@pricePre[ord]), pricePost = unname(m@pricePost[ord]),
         fit = fit, post = post)
}
