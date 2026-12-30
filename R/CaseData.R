#' Eldorado and Caesars in Atlantic City
#'
#' Eldorado's 2020 acquisition of Caesars brought Tropicana, Harrah's and
#' Caesars under common ownership in Atlantic City. Casinos keep a share of
#' wagers on slot machines and table games. After the merger, the combined
#' firm could use earnings from both activities at all three properties to
#' meet its debt payments.
#'
#' The nine casinos handled about 25 billion dollars in slot wagers and
#' 5 billion in table wagers. Each property contributes its debt payment
#' once, even though it earns revenue from both games.
#'
#' Replacing fixed debt payments with observed postmerger payments for
#' all owners adds 1.19 percentage points to the predicted slot price
#' increase but only 0.04 points for table games. The example reconstructs
#' this comparison from the paper's reported effects. It weights each
#' property's price change by its initial price times its postmerger
#' wagers within each game (a Paasche index). Differences use unrounded
#' indices.
#'
#' The original Figure 6 mixed some slot and table wagers when grouping
#' properties. See \code{\link{casinoCalibration}} for the historical
#' calibration and the correction. The example here uses rounded table
#' entries and observed prices, so the indices can differ from a new
#' solution using fitted prices.
#'
#' Following Appendix E.5, the three merging properties have assumed
#' slot margins of one, reflecting approximately zero slot marginal costs.
#' Six other slot margins and Bally's table margin are unavailable.
#' The second Atlantic City exercise in
#' \code{vignette("debt-default-merger", package = "financial")} fits
#' these inputs with independent uniform premerger outside shares.
#'
#' The FTC's August 25, 2020 order required divestitures in South Lake
#' Tahoe and Bossier City-Shreveport. A separate sale in Kansas City
#' made the conditional provision in paragraph II.F unnecessary.
#' The order required no Atlantic City divestiture. The example treats
#' Bally's as independent throughout, reflecting its separate sale to
#' \href{https://www.sec.gov/Archives/edgar/data/1747079/000174707921000071/baly-20201231.htm}{Twin River in November 2020}.
#' \href{https://www.ftc.gov/legal-library/browse/cases-proceedings/191-0158-eldorado-resorts-caesars-entertainment-matter}{FTC case},
#' \href{https://www.ftc.gov/system/files/documents/cases/1910158c4721eldoradofinalorder.pdf}{FTC order}.
#'
#' @format A nine-row data frame. \code{property} identifies the casino.
#' \code{ownerPre} and \code{ownerPost} identify the pre- and postmerger owners.
#' \code{debtPre} and \code{debtPost} are property-level interest
#' payments in millions of dollars before and after the merger.
#' Fields beginning with \code{slot} or \code{table} give the wager share
#' (\code{Share}), casino win per dollar wagered (\code{Price}) and margin as a
#' fraction of price (\code{Margin}). The \code{effects} attribute gives fractional price
#' and output changes by property and market under no debt (Base),
#' unchanged payments (Fixed) and updated payments (Observed). The
#' \code{marketSize} attribute gives total slot and table game wagers from
#' Table 4 in millions of US dollars, named by market.
#' @source \insertCite{debt2025;textual}{financial}, Section 4, Tables 4 and 5 and Appendix E.4--E.5,
#' supplied the data and benchmarks. The published article is \insertCite{debt2026;textual}{financial}.
#' @references \insertAllCited{}
#' @seealso \code{\link{debt_fit}}, \code{\link{casinoCalibration}}
#' @examples
#' # Taragin et al. (2025), Table 5. Reweight by postmerger wagers.
#' d <- casinos
#' effects <- attr(d, "effects")
#' paasche <- function(game, p, s) {
#'   z <- subset(effects, market == game)
#'   z <- z[match(d$property, z$property), ]
#'   vapply(c("Base", "Fixed", "Observed"), function(k) {
#'     q <- s * (1 + z[[paste0("output", k)]])
#'     100 * weighted.mean(z[[paste0("price", k)]], p * q)
#'   }, numeric(1))
#' }
#' pct <- with(d, rbind(slots = paasche("slots", slotPrice, slotShare),
#'                      tables = paasche("tables", tablePrice, tableShare)))
#' # Price increases in percent and the impact of updating payments in percentage points.
#' round(cbind(pct, updatePP = pct[, "Observed"] - pct[, "Fixed"]), 2)
"casinos"

#' Historical calibration for the Atlantic City casino merger
#'
#' How much do debt payments change the predicted price of gambling
#' after the merger? With full-precision inputs, the overall price increase
#' is 3.096 percent under standard Logit without debt (Base), 3.376 percent
#' if debt payments stay fixed (Fixed) and 4.381 percent if they change to
#' their observed postmerger levels (Observed). Updating payments adds 1.01
#' percentage points, computed from the unrounded indices. Base uses
#' its own demand and cost estimates.
#'
#' The example prices each game's postmerger wagers at the original
#' and new prices. It weights the two percentage changes by premerger
#' wager volume. The two debt scenarios hold the distribution of outside
#' utility fixed and allow the outside share to change.
#'
#' In the published Figure 6, sorting the products without reordering
#' the market labels mixed wagers across games. The published fixed
#' and observed increases were 3.0 and 3.5 percent for slots and 1.4
#' and 1.8 percent for table games. The vignette groups by game and
#' keeps the distribution of outside utility fixed as prices change.
#'
#' In the debt model, Harrah's and Caesars have a common owner and zero
#' fitted slot costs.
#' Their fitted slot prices coincide before the merger and again after
#' it, despite different observed prices. The two casinos have matching
#' slot price changes within each debt scenario in Table 5. The no-debt
#' model gives different changes. The separate rounded-input exercise
#' in the vignette holds initial prices at their observed values.
#'
#' Use \code{antitrust::specify_model()} with these coefficients and costs
#' to solve for debt-model prices. No postmerger prices are stored.
#' The historical debt demand optimizer returned code 52 in a replay.
#' The Base model implies three negative slot costs. Its warning is expected.
#' These inputs preserve the historical comparison for replication.
#' For a new calibration using the rounded tables see \code{\link{casinos}}.
#'
#' @format A list containing an 18-row data frame \code{products}, named
#' market sizes \code{mktSize} (millions of dollars wagered), debt-model
#' price slopes \code{alpha}, two Beta shapes \code{shareOutParm} for
#' premerger outside shares and separate standard Logit slopes \code{baseAlpha}.
#' Each row identifies a property (\code{productID}), game (\code{marketID}),
#' owners (\code{ownerPre}, \code{ownerPost}), observed casino win per dollar
#' wagered (\code{prices}), fitted debt-model marginal cost (\code{mcPre}),
#' utility intercepts (\code{meanval} for debt, \code{baseMeanval} for standard
#' Logit) and payment contributions (\code{debtPre}, \code{debtPost}, in
#' millions of dollars). Payments are counted once per property on slots.
#' @source \insertCite{debt2025;textual}{financial}, Section 4 and Appendix E.5,
#' and the replication inputs for \insertCite{debt2026;textual}{financial}.
#' Adapted from Charles Taragin (2026), Replication package for
#' "Financial Structure and Mergers", version 1.0.1, Zenodo,
#' \doi{10.5281/zenodo.19430532}
#' (\href{https://creativecommons.org/licenses/by/4.0/}{CC BY 4.0}).
#' We reshaped the casino data by game, converted payments and wager totals
#' to millions of dollars and added reconstructed calibration estimates.
#' See \code{data-raw/casinoCalibration.R} in the package repository.
#' @references \insertAllCited{}
#' @seealso \code{\link{casinos}} for rounded inputs and Table 5 effects,
#'   \code{\link{DebtFit-class}} for the fitted pricing model.
#' @examples
#' cal <- financial::casinoCalibration
#' x <- cal$products
#' games <- names(cal$mktSize)
#' ctrl <- list(tol = 1e-10, NM = FALSE)
#' historical <- antitrust::specify_model(financial::model_spec("debt"),
#'     parameters = list(alpha = cal$alpha, meanval = x$meanval,
#'                       shareOutParm = cal$shareOutParm),
#'     prices = x$prices, mcPre = x$mcPre, mktSize = cal$mktSize,
#'     productID = x$productID, marketID = x$marketID,
#'     ownerPre = x$ownerPre, debtPre = x$debtPre, control.equ = ctrl)
#' pooled <- antitrust::simulate(historical,
#'     updates = x[c("productID", "marketID", "ownerPost")])
#' updated_payments <- antitrust::simulate(pooled,
#'     updates = x[c("productID", "marketID", "debtPost")])
#' for (fit in list(historical, pooled, updated_payments)) {
#'     stopifnot(all(antitrust::checkEquilibrium(fit)$status == "pass"))
#' }
#'
#' no_debt <- vapply(games, function(game) {
#'     z <- x[x$marketID == game, ]
#'     no_debt_fit <- antitrust::specify_model(antitrust::model_spec("logit", "bertrand"),
#'         parameters = list(alpha = cal$baseAlpha[[game]], meanval = z$baseMeanval),
#'         prices = z$prices, ownerPre = z$ownerPre, labels = z$productID,
#'         control.equ = ctrl)
#'     merged <- antitrust::simulate(no_debt_fit, ownerPost = z$ownerPost)
#'     100 * as.numeric(antitrust::calcPriceDelta(merged, market = TRUE, index = "paasche"))
#' }, numeric(1))
#' price_index <- function(fit) {
#'     prices <- financial::financial_results(fit)$prices
#'     q <- antitrust::calcShares(fit, pre = FALSE, insideOnly = TRUE)
#'     markets <- fit@model@marketID
#'     100 * (tapply(prices$post * q, markets, sum) /
#'            tapply(prices$pre * q, markets, sum) - 1)
#' }
#' changes <- rbind(Base = no_debt, Fixed = price_index(pooled)[games],
#'                  Observed = price_index(updated_payments)[games])
#' overall <- drop(changes %*% cal$mktSize / sum(cal$mktSize))
#' # Price increases in percent.
#' round(cbind(changes, overall), 3)
#' # Added price increase from updating payments, in percentage points.
#' round(c(updatePP = unname(overall["Observed"] - overall["Fixed"])), 2)
"casinoCalibration"
