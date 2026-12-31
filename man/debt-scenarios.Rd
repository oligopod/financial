\name{debt-scenarios}
\alias{debt-scenarios}
\alias{debt_change}
\alias{coef.DebtFit}
\alias{update.DebtFit}
\alias{respecify,DebtFit-method}
\alias{validate_counterfactual,DebtFit-method}
\alias{simulate_steps,DebtFit-method}
\title{Entry, exit, changes in demand and sequential debt scenarios}
\description{
Use \code{\link[antitrust]{counterfactual}} with any of the ten debt
games. Solve simultaneous changes together. Use \code{\link[antitrust]{add_step}}
when firms can choose again between changes.
}
\usage{
debt_change(debt = NULL, financing = NULL, ..., label = NULL)
\method{coef}{DebtFit}(object, ...)
\method{update}{DebtFit}(object, ..., evaluate = TRUE)
\S4method{respecify}{DebtFit}(object, demand = NULL, conduct = NULL, ...,
    parameters = NULL, meanval = NULL, alpha = NULL, gamma = NULL,
    mcPre = NULL, debtPre = NULL, ownerPre = NULL, bargpowerPre = NULL,
    financingPre = NULL, mktSize = NULL, shareOutParm = NULL,
    preserve = c("costs", "baseline"), at = NULL)
\S4method{validate_counterfactual}{DebtFit}(object, counterfactual)
\S4method{simulate_steps}{DebtFit}(object, last_result, steps, ...)
}
\arguments{
\item{object}{A \code{\linkS4class{DebtFit}}.}
\item{...}{Named inputs to replace in \code{update()}. For
\code{debt_change()}, simultaneous fields for \code{antitrust::counterfactual()}.
Reserved otherwise.}
\item{debt,financing}{Absolute nonnegative fixed debt contributions and
per-win auction expenses for incumbents. Supply one value per active row
or name selected rows. Omitted rows retain their obligations.}
\item{label}{Optional label for the step.}
\item{evaluate}{If false, return the call without running it.}
\item{demand,conduct}{New model choices from \code{\link{model_spec}}.}
\item{preserve}{Keep production costs by default or match baseline prices
and expected units. See \code{\link{model_transition}}.}
\item{at}{Positive reference prices for a fixed-cost demand conversion.
Name every row by label or product ID for nonuniform prices if fitting
reordered rows. Defaults to the reported pre-change prices.}
\item{parameters}{Optional list of demand parameters in place of individual
arguments. After a product change, \code{logOutside} records the log of the
original inside index used to scale outside odds. Alternatively,
\code{referencePrices} resets that benchmark at the supplied prices.}
\item{meanval}{Logit utility intercepts or positive CES weights.}
\item{alpha,gamma}{Negative Logit price slopes or CES elasticities above one,
one per market, optionally named by market ID.}
\item{mcPre,debtPre,ownerPre}{Baseline production costs, row contributions to
fixed debt and owner IDs. A named product ID applies to all its markets.
Use unique row labels for market-specific contributions after sorting.}
\item{bargpowerPre,financingPre}{Buyer powers for bargaining or per-win
expenses for auctions. When entering
bargaining in baseline mode, specify powers for all products.}
\item{mktSize}{Potential units for Logit, expenditure for CES, by market.}
\item{shareOutParm}{Positive Beta shape parameters at the original benchmark.}
\item{counterfactual}{An \code{antitrust} proposal. Validation checks the
types of changes. Each step checks names and values against the active market.}
\item{last_result,steps}{The previous result or \code{NULL}, and the ordered
steps used by the path solver. Normally call \code{simulate()} instead.}
}
\details{
\code{coef()} returns the stored demand parameters. \code{update()} reruns
a recorded calibration with revised observations in original input order.
For fits without a recorded calibration it calls \code{respecify()}, which
solves a new baseline from primitives in fitted order. To convert
demand, supply the new slope. See \code{\link{model_transition}} for
the two ways of computing target market size and quality.
Alternatively, supply both \code{meanval} and \code{mktSize} explicitly
alongside the target slope in fixed-cost mode. This bypasses the automatic
conversion. Within a demand system, the default mode preserves outside
utility unless the benchmark or Beta law is explicitly reset.

\code{simulate(fit, counterfactual(...))} starts from the pre-change market.
The \code{ownership}, \code{costs}, \code{bargaining} and \code{quality}
fields change incumbents. Use firm IDs for full ownership. Fractional
ownership is unavailable. Named vectors can target a subset by unique row
label or product ID. Changes in production costs are proportional except
for additive Logit auction costs. A quality change of 0.05 multiplies
attractiveness by 1.05, adding \code{log1p(.05)} to the Logit intercept
or multiplying the CES weight by 1.05.

\code{exit} removes active product IDs, labels or row indices. A logical
vector marks rows to retain. The product must leave every market.
After ownership changes, a continuing firm retains its exiting products'
payment contributions on its first remaining row. A firm with no remaining
product leaves the analysis and has no reported post-change default risk.

\code{entry} adds one \code{\link[antitrust]{entrant}} or a list after
incumbent changes. Use a fresh product and firm name. The scalar
\code{meanval} and cost apply in every market. Optional \code{debt} is a
single fixed payment for the firm (default zero), booked once on the first
market row. Auction entrants may set \code{financing} and bargaining entrants
may set \code{bargpower}. Their defaults are zero and one half.
At least one active product is required. Unnamed vectors follow the
active row order at the start of the step. Entrants appear at the end of
the lineup for subsequent steps. If fitting reordered rows, name nonuniform
product vectors in proposals and respecifications, including reference
prices. Identify exits by product ID or use a named row mask. Direct simulations
can confirm positional changes with \code{fitted_order = TRUE}.

Use \code{debt_change()} to set incumbent obligations within a path.
Replacements precede exit. Debt on an exiting row stays with its continuing
owner. If a product spans markets, use unique row labels or active row
order for fixed debt to avoid counting a payment twice. Auctions require
a single market. Fixed debt affects solvency at given bids. Per-win
financing enters the bid as a cost. Use \code{entrant()} for a new firm's
terms.

The \code{DebtMarket} state represents all ten games. The original
\code{LogitDebt} assumes Logit Bertrand pricing and cannot represent CES
expenditure shares or auction payments. Both use the same \code{DebtFit}
interface for scenarios.

Direct vector updates to ownership, debt and financing are described in
\code{\link{DebtFit-lifecycle}}. Use those separately from a proposal.
}
\value{
\code{debt_change()} returns a one-step \code{Counterfactual}.
\code{coef()} returns a list. A respecification, evaluated update or one
simulated step returns a \code{DebtFit}. A multi-step simulation returns an
\code{\link[antitrust:CounterfactualPath-class]{CounterfactualPath}}. Each result compares its own
endpoints. \code{simulate_steps()} returns the internal list of results.
Validation returns true invisibly for supported fields.
}
\examples{
fit <- financial::synthetic_market("logit", "bertrand", seed = 71)
new_firm <- antitrust::entrant("X", coef(fit)$meanval[1], calcMC(fit)[1])
first <- antitrust::counterfactual(entry = new_firm, costs = c("2" = -.05))
path <- antitrust::simulate(fit, antitrust::add_step(first, exit = "X"))
refinance <- debt_change(debt = c("1" = 0.01))
calcPrices(antitrust::simulate(fit, antitrust::add_step(first, refinance)))
calcPrices(path)
financial_results(antitrust::final_result(path))$prices
calcPrices(antitrust::respecify(fit, conduct = "moncom"))
}
