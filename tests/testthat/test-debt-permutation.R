# Keep the economic identities (product, market) fixed. Renaming C and D
# forces the model to swap their columns even after sorting the input rows.
debt_permutation_case <- function(n, swap = FALSE) {
    s <- rbind(
        c(.082, .089, .422, .407),
        c(.079, .086, .387, .448),
        c(.077, .094, .405, .424),
        c(.083, .097, .382, .438)
    )[seq_len(n), ]
    size <- seq(.91, 1.12, length.out = n)
    alpha <- -seq(.94, 1.08, length.out = n)

    # Positive payments leave a solvent simplex for each firm. If U is
    # uniform on that simplex and b is its intercept on a market axis,
    # E[U] = b/(n+1) and E[U^2] = 2*b*E[U]/(n+2) on that axis.
    # Iterate the markup equation to supply consistent observed margins.
    markup <- -1 / (alpha * (1 - s))
    for (i in seq_len(40)) {
        profit <- size * s * markup
        slack <- c(.37, .28, .39, .42) * apply(profit, 2, min)
        b <- rep(slack, each = n) / profit
        u <- b / (n + 1)
        outside <- (u - 2 * b * u / (n + 2)) / (1 - u)
        markup <- -1 / (alpha * (1 - s * (1 - outside)))
    }
    owners <- if (swap) c("A", "B", "D", "C") else LETTERS[1:4]
    price <- 6 + markup
    rows <- data.frame(
        productID = rep(letters[1:4], each = n),
        marketID = rep(as.character(seq_len(n)), 4),
        ownerPre = rep(owners, each = n),
        ownerPost = rep(c("A", "A", owners[3:4]), each = n),
        prices = c(price), shares = c(s), margins = c(markup / price),
        debtPre = rep((colSums(profit) - slack) / n, each = n)
    )
    if (swap) rows <- rows[order(rows$marketID, rows$productID, decreasing = TRUE), ]
    list(rows = rows, size = size, alpha = alpha, outside = outside, owners = owners)
}

# Exercise the actual integration and ownership mapping on every push,
# without repeatedly solving for costs and prices inside the optimizer.
debt_at_observed_prices <- function(x) {
    d <- x$rows
    d <- d[order(d$ownerPre, d$productID, d$marketID), ]
    model <- methods::new("LogitDebt", marketID = d$marketID, productID = d$productID,
        ownerPre = d$ownerPre, ownerPost = d$ownerPost, mktSize = x$size,
        subset = rep(TRUE, nrow(d)), mcDelta = rep(0, nrow(d)), priceStart = d$prices,
        shares = d$shares, prices = d$prices, margins = d$margins,
        debtPre = d$debtPre, debtPost = d$debtPre, shareOutParm = c(1, 1),
        parmsStart = c(x$alpha, 1, 1), labels = paste(d$productID, d$marketID),
        pricePre = d$prices, pricePost = d$prices, mcPre = rep(6, nrow(d)),
        mcPost = rep(6, nrow(d)), slopes = list(alpha = x$alpha,
            meanval = log(d$shares) - x$alpha * d$prices))
    idx <- order(d$productID, d$marketID)
    outside <- calcShares(model, outSideOnly = TRUE)[, x$owners]
    expect_equal(unname(outside), x$outside, tolerance = 1e-8)
    list(pre = unname(calcShares(model)[idx]),
         post = unname(calcShares(model, pre = FALSE)[idx]))
}

debt_permutation_refit <- function(x) {
    fit <- do.call(debt_fit, c(as.list(x$rows), list(mktSize = x$size,
        density = "uniform", parmsStart = c(x$alpha, 1, 1),
        control.equ = list(NM = FALSE, tol = 1e-9))))
    m <- fit@model
    idx <- order(m@productID, m@marketID)
    expect_identical(paste(m@productID, m@marketID)[idx],
        sort(paste(x$rows$productID, x$rows$marketID)))
    for (pre in c(TRUE, FALSE)) {
        p <- if (pre) m@pricePre else m@pricePost
        mc <- if (pre) m@mcPre else m@mcPost
        owner <- if (pre) m@ownerPre else m@ownerPost
        firm_share <- stats::ave(calcShares(fit, pre), owner, m@marketID, FUN = sum)
        alpha <- m@slopes$alpha[as.integer(m@marketID)]
        expect_lt(max(abs(p - mc + 1 / (alpha * (1 - firm_share)))), 1e-7)
    }
    invisible(capture.output(report <- summary(m, market = TRUE)))
    markets <- as.character(seq_along(x$size))
    expect_identical(sort(report$marketID), markets)
    expect_length(report$paasche, length(markets))
    expect_true(all(is.finite(report$paasche)))
    expect_gt(max(abs(report$paasche)), 1e-4)
    list(alpha = m@slopes$alpha,
         prices = unname(c(m@pricePre[idx], m@pricePost[idx])),
         shares = unname(c(calcShares(fit)[idx], calcShares(fit, FALSE)[idx])),
         paasche = report$paasche[match(markets, report$marketID)])
}

for (n in 3:4) {
    test_that(paste(n, "markets preserve debt shares when rivals swap positions"), {
        base <- debt_at_observed_prices(debt_permutation_case(n))
        swapped <- debt_at_observed_prices(debt_permutation_case(n, TRUE))
        expect_equal(swapped, base, tolerance = 1e-8)
    })

    test_that(paste(n, "markets preserve debt equilibria after permuting and refitting"), {
        skip_if(Sys.getenv("FINANCIAL_EXTENDED_TESTS") != "1", "extended validation")
        base <- debt_permutation_refit(debt_permutation_case(n))
        swapped <- debt_permutation_refit(debt_permutation_case(n, TRUE))
        expect_equal(swapped, base, tolerance = 1e-7)
    })
}
