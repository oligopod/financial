# Rebuild from the package root. No postmerger prices or simulated results.
# Adapted from Charles Taragin (2026), Replication package for "Financial
# Structure and Mergers", version 1.0.1, https://doi.org/10.5281/zenodo.19430532
# CC BY 4.0, https://creativecommons.org/licenses/by/4.0/
# code/replication/data/casino_data.csv (Git blob 5ddc16a690a585ec91f3caf593263b79a45f8984).
# Payments are the absolute pre expense and the negative part of post
# expense on lines 15 + 16. The final four columns are fitted parameters:
# nonnegative debt-model costs and separate Logit mean values reconstructed
# with the historical MergerDebt and antitrust 0.99.30 routines, respectively.
d <- read.csv("data-raw/casinoCalibration.csv", stringsAsFactors = FALSE)
alpha <- c(slots = -13.1619862799109, tables = -15.2646089000695)
shape <- c(1.00039128252031, 1.50746625208769)
base_alpha <- c(slots = -12.9176814220287, tables = -14.5569135818943)
size <- c(slots = sum(d$slotHandle), tables = sum(d$tableHandle)) / 1000

# Use millions for both handle and payments, as in casinos. Normalize
# within-game shares and recover values up to a market-specific constant.
rows <- data.frame(
    productID = rep(d$property, 2), marketID = rep(names(size), each = nrow(d)),
    ownerPre = rep(d$ownerPre, 2), ownerPost = rep(d$ownerPost, 2),
    prices = c(d$slotPrice, d$tablePrice), mcPre = c(d$slotCost, d$tableCost),
    debtPre = c(d$debtPre, numeric(nrow(d))) / 1000,
    debtPost = c(d$debtPost, numeric(nrow(d))) / 1000,
    baseMeanval = c(d$slotBase, d$tableBase), stringsAsFactors = FALSE)
share <- c(d$slotShare / sum(d$slotShare), d$tableShare / sum(d$tableShare))
rows$meanval <- log(share) - alpha[rows$marketID] * rows$prices
casinoCalibration <- list(products = rows, mktSize = size, alpha = alpha,
                          shareOutParm = shape, baseAlpha = base_alpha)
save(casinoCalibration, file = "data/casinoCalibration.rda", version = 2)
