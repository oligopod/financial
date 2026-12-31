\name{model_capabilities}
\alias{model_capabilities,DebtFit-method}
\alias{model_capabilities,BankFit-method}
\alias{validate_counterfactual,BankFit-method}
\title{Inspect and validate financial scenarios before solving}
\description{
Inspect the operations available on a debt or bank fit. Check a proposed
change against the fitted market without computing new equilibrium prices.
}
\usage{
\S4method{model_capabilities}{DebtFit}(object)
\S4method{model_capabilities}{BankFit}(object)
\S4method{validate_counterfactual}{BankFit}(object, counterfactual)
}
\arguments{
\item{object}{A fitted debt or bank market.}
\item{counterfactual}{A proposal from \code{antitrust::counterfactual()}.}
}
\details{
Debt games differ in the units of cost changes, bargaining powers and
availability of per-win financing. See \code{\link{debt_change}}.
For a bank merger, specify one ownership change with one owner per bank.
The two merging banks are identified in fitted order. Use the direct
\code{pair} argument to \code{simulate()} to select the buyer explicitly.
}
\value{
\code{antitrust::model_capabilities()} returns a data frame with operation,
status and reason. A successful bank validation returns the proposal
invisibly. Validation makes no claim about equilibrium existence.
}
\examples{
fit <- financial::synthetic_market("logit", "moncom", seed = 71)
antitrust::model_capabilities(fit)
}
