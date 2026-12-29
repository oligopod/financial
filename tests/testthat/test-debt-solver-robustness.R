# Equilibria recorded from financial 71a37b0 (tools/make-debt-golden.R) on
# synthetic merger markets in the style of the debt Monte Carlo design. The
# reference solver integrated adaptively to 1e-9; the fixed rules must
# reproduce its prices.
golden <- readRDS(test_path("fixtures", "debt-golden.rds"))
case_for <- function(seed, n = 1) {
    keep <- vapply(golden, function(g) g$spec$seed == seed && g$spec$n == n, logical(1))
    golden[[which(keep)]]$case
}

solve_case <- function(case, control.equ = list(NM = FALSE, tol = 1e-9)) {
    fit <- do.call(antitrust::specify_model, c(list(financial::model_spec("debt")), case$args,
        list(control.equ = control.equ)))
    post <- antitrust::simulate(fit, updates = case$updates)
    m <- post@model
    ord <- order(m@productID, m@marketID)
    list(pre = unname(m@pricePre[ord]), post = unname(m@pricePost[ord]), fit = post)
}

test_that("one- and two-market equilibria match the recorded reference revision", {
    for (g in golden) {
        skip_if(!is.null(g$error))
        sol <- solve_case(g$case)
        expect_equal(sol$pre, g$pricePre, tolerance = 1e-7)
        expect_equal(sol$post, g$pricePost, tolerance = 1e-7)
        expect_true(all(antitrust::checkEquilibrium(sol$fit, tolerance = 1e-6)$status == "pass"))
    }
})

test_that("infeasible trial prices no longer print solver errors", {
    # The reference revision printed "Error : default conditioning has zero
    # solvent probability" from inside BB::dfsane on this market and
    # discarded those solver runs.
    g <- golden[[which(vapply(golden, function(g) isTRUE(g$spec$noisy), logical(1)))]]
    shown <- capture.output(sol <- solve_case(g$case, control.equ = list(tol = 1e-9)), type = "output")
    expect_false(any(grepl("^Error", shown)))
    expect_equal(sol$post, g$pricePost, tolerance = 1e-7)
})

test_that("the antitrust default Nelder-Mead pre-search is not required", {
    g <- golden[[5]]
    default <- solve_case(g$case, control.equ = list(tol = 1e-9))
    expect_equal(default$post, g$pricePost, tolerance = 1e-7)
})

test_that("an infeasible starting point remains a classed error for the caller", {
    # Raising the merging party's payment by half leaves the merged firm no
    # solvent state at premerger prices. The caller can retry other starts.
    case <- case_for(205, 2)
    party <- case$updates$productID == "2"
    case$updates$debtPost[party] <- case$args$debtPre[party] * 1.5
    expect_error(solve_case(case), class = "financial_zero_survival")
})

test_that("three to six markets solve and pass the pricing checks", {
    skip_on_cran()
    make <- function(seed, nMarkets, nFirms, partial) {
        set.seed(seed)
        outMargin <- 100 * runif(nMarkets, .1, .9)
        s <- t(replicate(nMarkets, { x <- rgamma(nFirms, 2.5); x / sum(x) }))
        if (partial) {
            odd <- seq_len(nMarkets) %% 2 == 1
            s[odd, 3:nFirms] <- s[odd, 3:nFirms] + (s[odd, 2] - 1e-3) / (nFirms - 2)
            s[odd, 2] <- 1e-3
        }
        out <- matrix(runif(nMarkets * nFirms), nMarkets)
        mc <- (100 - outMargin) * matrix(runif(nFirms * nMarkets, .8, 1.2), nMarkets)
        alpha <- -1 / outMargin
        be <- s * (1 - out)
        markup <- -1 / (alpha * (1 - be))
        price <- markup + mc
        debt <- colSums(markup * be)
        rows <- expand.grid(marketID = as.character(seq_len(nMarkets)),
            productID = as.character(seq_len(nFirms)), stringsAsFactors = FALSE)
        firm <- as.integer(rows$productID)
        list(args = list(parameters = list(alpha = setNames(alpha, seq_len(nMarkets)),
                meanval = as.numeric(log(s) - log(s[, 1]) - alpha * (price - price[, 1])),
                shareOutParm = c(1, 1)), prices = as.numeric(price), mcPre = as.numeric(mc),
                debtPre = ifelse(rows$marketID == "1", debt[firm], 0), marketID = rows$marketID,
                productID = rows$productID, ownerPre = rows$productID,
                mktSize = setNames(rep(1, nMarkets), seq_len(nMarkets))),
             updates = data.frame(productID = rows$productID, marketID = rows$marketID,
                ownerPost = ifelse(firm == 2L, "1", rows$productID)))
    }
    for (x in list(list(7, 3, 3, FALSE), list(8, 4, 4, TRUE), list(9, 6, 3, TRUE))) {
        sol <- solve_case(do.call(make, x))
        expect_true(all(antitrust::checkEquilibrium(sol$fit, tolerance = 1e-6)$status == "pass"))
        expect_true(all(is.finite(sol$post)))
    }
})
