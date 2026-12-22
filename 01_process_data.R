# Reads all mpox files (2022-2026) and builds the weekly time series
library(tidyverse)   # tidyverse >= 2.0.0 already loads lubridate

# Settings ##############################################################
data_dir <- "data"
out_dir  <- "output"
classi_keep <- c(1, 3)          # 1 = confirmado (laboratorial), 3 = provavel

# Candidate names (lower case), in order of preference
cols_uf     <- c("sg_uf_not", "sg_uf")   # state of notification, then residence
cols_report <- c("dt_notific")           # put "dt_digita" first if all files have it

dir.create(out_dir, showWarnings = FALSE)

# Reading ###############################################################
parse_date_br <- function(x) {
  x <- str_sub(str_trim(x), 1, 10)
  out <- as.Date(rep(NA, length(x)))
  iso <- str_detect(x, "^\\d{4}-") %in% TRUE
  out[iso]  <- ymd(x[iso], quiet = TRUE)
  out[!iso] <- dmy(x[!iso], quiet = TRUE)
  out
}

uf_codes <- c(
  "11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA", "16" = "AP",
  "17" = "TO", "21" = "MA", "22" = "PI", "23" = "CE", "24" = "RN", "25" = "PB",
  "26" = "PE", "27" = "AL", "28" = "SE", "29" = "BA", "31" = "MG", "32" = "ES",
  "33" = "RJ", "35" = "SP", "41" = "PR", "42" = "SC", "43" = "RS", "50" = "MS",
  "51" = "MT", "52" = "GO", "53" = "DF")

# Accepts both "SP" and the IBGE code 35
parse_uf <- function(x) {
  x <- str_to_upper(str_trim(x))
  uf <- coalesce(unname(uf_codes[x]), x)
  if_else(uf %in% uf_codes, uf, NA_character_)
}

pick_col <- function(df, candidates, file) {
  found <- intersect(candidates, names(df))
  if (length(found) == 0)
    stop(basename(file), ": none of these columns found: ",
         paste(candidates, collapse = ", "),
         "\nColumns available: ", paste(names(df), collapse = ", "))
  found[1]
}

# Everything is read as text, lower-cased and reduced to the columns needed,
# so differences in names and types between years no longer matter
read_mpox <- function(file) {
  raw <- read_csv2(file, col_types = cols(.default = col_character()),
                   show_col_types = FALSE) %>%
    rename_with(str_to_lower)
  
  col_uf     <- pick_col(raw, cols_uf, file)
  col_report <- pick_col(raw, cols_report, file)
  pick_col(raw, "dt_sin_pri", file)
  pick_col(raw, "classi_fin", file)
  message(basename(file), ": ", nrow(raw), " rows | state = ", col_uf,
          " | report date = ", col_report)
  
  raw %>% transmute(
    file       = basename(file),
    nu_notific = if ("nu_notific" %in% names(raw)) nu_notific else NA_character_,
    dt_sin_pri = parse_date_br(dt_sin_pri),
    dt_report  = parse_date_br(.data[[col_report]]),
    classi_fin = as.integer(classi_fin),
    uf         = parse_uf(.data[[col_uf]])
  )
}

files <- list.files(data_dir, pattern = "\\.csv$", full.names = TRUE)
if (length(files) == 0) stop("No .csv files found in ", data_dir)
df_all <- map(files, read_mpox) %>% list_rbind()

# Checks ################################################################
print(df_all %>% count(file, classi_fin) %>%
        pivot_wider(names_from = classi_fin, values_from = n, values_fill = 0))

n_dup <- df_all %>% filter(!is.na(nu_notific)) %>%
  count(nu_notific, dt_report, uf) %>% filter(n > 1) %>% nrow()
if (n_dup > 0)
  warning(n_dup, " notifications appear more than once (same number, date and ",
          "state). Check whether the files overlap. Nothing was removed.")

# Filtering probable + confirmed, adding epiweeks #######################
df <- df_all %>%
  filter(classi_fin %in% classi_keep) %>%
  mutate(
    valid_onset  = !is.na(dt_sin_pri) & dt_sin_pri >= as.Date("2022-01-02") &
      dt_sin_pri <= Sys.Date(),
    valid_report = !is.na(dt_report) & dt_report <= Sys.Date())

message("Confirmed + probable: ", nrow(df),
        " | missing/implausible onset date: ", sum(!df$valid_onset),
        " | missing/future report date: ", sum(!df$valid_report),
        " | unknown state: ", sum(is.na(df$uf)))

df <- df %>%
  filter(valid_onset) %>%
  mutate(
    dt_report   = if_else(valid_report, dt_report, as.Date(NA)),
    week_start  = floor_date(dt_sin_pri, "week", week_start = 7),  # Sunday
    ano_sin_pri = epiyear(dt_sin_pri),
    sem_sin_pri = epiweek(dt_sin_pri),
    ano_report  = epiyear(dt_report),
    sem_report  = epiweek(dt_report)) %>%
  select(-valid_onset, -valid_report)

# Weekly series, Brazil and states ######################################
# Last complete epiweek (Sunday-Saturday), from the latest report date of any
# classification
last_report <- max(df_all$dt_report[df_all$dt_report <= Sys.Date()], na.rm = TRUE)
last_week   <- floor_date(last_report + 1, "week", week_start = 7) - 7

series <- bind_rows(df %>% mutate(uf = "Brasil"), df %>% filter(!is.na(uf))) %>%
  filter(week_start <= last_week) %>%
  count(uf, week_start, name = "casos") %>%
  complete(uf, week_start = seq(min(week_start), last_week, by = 7),
           fill = list(casos = 0L)) %>%
  mutate(ano = epiyear(week_start), semana = epiweek(week_start))

saveRDS(df, file.path(out_dir, "mpox_cases.rds"))
saveRDS(list(series = series, last_report = last_report, last_week = last_week),
        file.path(out_dir, "mpox_series.rds"))

# Overall time series, Brazil ###########################################
p <- series %>% filter(uf == "Brasil") %>%
  ggplot(aes(week_start, casos)) +
  geom_line(color = "#1f5f8b") +
  scale_x_date(date_breaks = "6 months", date_labels = "%m/%Y") +
  labs(x = "Semana epidemiológica de início dos sintomas", y = "Casos",
       title = "Mpox no Brasil, casos confirmados e prováveis") +
  theme_minimal()
ggsave(file.path(out_dir, "serie_brasil.png"), p, width = 9, height = 4, dpi = 200,
       bg = "white")