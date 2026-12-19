\name{run_app}
\alias{run_app}
\title{Launch CodebookR}
\usage{run_app(launch.browser = TRUE, host = "127.0.0.1", port = NULL)}
\arguments{
\item{launch.browser}{Set to \code{FALSE} to start the app without opening a browser.}
\item{host}{IP address for the app. The default restricts access to this computer.}
\item{port}{Port number. Leave this as \code{NULL} to let Shiny choose a port.}
}
\description{
Start CodebookR on your computer. In the Shiny app, compare survey responses
with your codebook and preview changes before you decide which steps to apply.

You only need the \pkg{ellmer} package and an API key if you want an AI
provider to read the codebook and suggest steps.
}
\value{The value returned by \code{shiny::runApp()}, invisibly.}
\examples{if (interactive()) run_app()}
