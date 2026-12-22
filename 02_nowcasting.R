# Nowcasting of mpox cases by onset week, for Brazil and each state
library(tidyverse)
library(nowcaster)   # install.packages("nowcaster")

# Settings ##############################################################
engine    <- "inla"  # "inla" or "mgcv" (does not need INLA)
Dmax      <- 10      # maximum delay (weeks)
wdw       <- 30      # window used to fit the model (weeks)
min_cases <- 50      # minimum number of cases in the window to fit a state

cases <- readRDS("output/mpox_cases.rds")
meta  <- readRDS("output/mpox_series.rds")
last_week <- meta$last_week

# Delay distribution: use it to choose Dmax #############################
delays <- cases %>%
  mutate(report_week = floor_date(dt_report, "week", week_start = 7),
         delay = as.numeric(report_week - week_start) / 7) %>%
  filter(!is.na(delay), report_week <= last_week)

recent <- delays %>% filter(delay >= 0, week_start >= last_week - 7 * (wdw + Dmax),
                            week_start <= last_week - 7 * Dmax)
message("Onset-to-report delay (weeks), quantiles 50/90/95/99%: ",
        paste(quantile(recent$delay, c(.5, .9, .95, .99)), collapse = " / "),
        " | beyond Dmax: ", round(100 * mean(recent$delay > Dmax), 1), "%",
        " | negative delays dropped: ", sum(delays$delay < 0))

# Nowcasting ############################################################
fit_nowcast <- function(d) {
  d <- d %>% filter(delay >= 0, delay <= Dmax, week_start >= last_week - 7 * wdw)
  if (nrow(d) < min_cases) return(NULL)
  
  # nowcaster takes the end of the series from each dataset, and versions before
  # 1.1.0 also drop the last week when the latest report falls on a Saturday. So:
  #  - an auxiliary row reported on the Sunday after the last week makes every
  #    version cut exactly at the last complete week (nowcaster removes the row)
  #  - K fills the weeks between the last onset and the national last week
  K <- as.integer((last_week - max(d$week_start)) / 7)
  d <- d %>% transmute(onset = week_start, report = report_week) %>%
    add_row(onset = last_week, report = last_week + 7)
  
  f <- switch(engine, inla = nowcasting_inla, mgcv = nowcasting_mgcv,
              stop("engine must be 'inla' or 'mgcv'"))
  f(dataset = d, date_onset = "onset", date_report = "report",
    Dmax = Dmax, wdw = wdw, K = K, use.epiweek = TRUE, silent = TRUE)$total
}

groups <- c(list(Brasil = delays), split(delays, delays$uf))

set.seed(2026)
nowcast <- imap(groups, function(d, uf) {
  message("Nowcasting: ", uf)
  tryCatch(fit_nowcast(d), error = function(e) {
    warning(uf, ": model failed - ", conditionMessage(e), call. = FALSE)
    NULL
  })
}) %>%
  list_rbind(names_to = "uf") %>%
  rename(week_start = dt_event) %>%
  # Only the last Dmax weeks are estimated; older ones are complete
  filter(week_start > last_week - 7 * Dmax) %>%
  # The final count cannot be lower than what has already been reported. This
  # matters mainly when K > 0, because nowcaster then ignores the latest reports
  left_join(meta$series %>% select(uf, week_start, casos),
            by = c("uf", "week_start")) %>%
  mutate(across(c(Median, LI, LS, LIb, LSb), ~ pmax(.x, casos))) %>%
  select(-casos)

if (nrow(nowcast) > 0 && max(nowcast$week_start) != last_week)
  warning("The nowcast does not reach the last complete week.")

message("With nowcasting: ", paste(unique(nowcast$uf), collapse = ", "))

saveRDS(list(nowcast = nowcast, engine = engine, Dmax = Dmax, wdw = wdw,
             min_cases = min_cases, last_week = last_week),
        "output/mpox_nowcast.rds")