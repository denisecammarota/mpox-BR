# Publishes the dashboard on Posit Connect Cloud
library(rsconnect)
stopifnot(Sys.getenv("MPOX_USER") != "", Sys.getenv("MPOX_PASSWORD") != "")

deployApp(
  appFiles = c("app.R", "output/mpox_series.rds", "output/mpox_nowcast.rds"),
  appName  = "mpox-brasil",
  appTitle = "Mpox Brasil",
  envVars  = c("MPOX_USER", "MPOX_PASSWORD"),
  forceUpdate = TRUE
)