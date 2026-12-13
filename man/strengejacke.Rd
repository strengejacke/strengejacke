\encoding{UTF-8}
\name{strengejacke-package}
\alias{strengejacke-package}
\alias{strengejacke}
\docType{package}
\title{Strenge Jacke!}
\description{
This package simply loads the packages associated with Strenge Jacke!, namely: \cr
sjPlot, sjmisc and sjstats.
}
\details{
\tabular{rl}{
Package: \tab strengejacke\cr
Type: \tab Package\cr
Version: \tab 0.1.0\cr
Date: \tab 2016-10-18\cr
License: \tab GPL-3\cr
}
}
\section{Bayesian model output}{
\code{sjPlot::plot_model()} and \code{sjPlot::tab_model()} use the regression
information provided by model objects such as \code{stanreg} from \pkg{rstanarm}
and \code{brmsfit} from \pkg{brms}.

\code{rstan::stan()} returns a \code{stanfit} object. For these models, use RStan
to summarize the parameters and \pkg{bayesplot} to plot their posterior
intervals. This example uses an eight-schools fit named \code{fit}.
\preformatted{
rstan::summary(fit, pars = c("mu", "tau", "theta"))$summary
draws <- rstan::extract(fit, permuted = FALSE)
bayesplot::mcmc_intervals(draws, pars = c("mu", "tau", "theta[1]"))
}
Replace the parameter names with those in your model.
}
\author{
Daniel Lüdecke \email{d.luedecke@uke.de}
}
