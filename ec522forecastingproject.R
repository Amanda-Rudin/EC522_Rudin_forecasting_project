# EC 522 Forecasting Project — BPA wind generation
# Runs everything: raw data (data/raw) -> results (results/)
# Open Forecasting-Project.Rproj first so paths start from the project folder.

# ---- 0. Setup ----
library(tidyverse); library(readxl); library(lubridate); library(fpp3)

dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables",  recursive = TRUE, showWarnings = FALSE)


# ---- 1. BPA data: combine 20 files -> monthly wind, hydro, load ----
files <- list.files("data/raw", pattern = "^(TotalWind|WindGen).*\\.xlsx?$", full.names = TRUE)
length(files)   # CHECK: should be 20

# 1a. Give matching columns the same name in every year
std_name <- function(x) {
  x <- tolower(x)
  case_when(
    str_detect(x, "date")                               ~ "datetime",
    str_detect(x, "wind")  & str_detect(x, "forecast")  ~ "wind_forecast",
    str_detect(x, "wind")  & str_detect(x, "basepoint") ~ "wind_basepoint",
    str_detect(x, "wind")                               ~ "wind_gen",
    str_detect(x, "solar") & str_detect(x, "forecast")  ~ "solar_forecast",
    str_detect(x, "solar") & str_detect(x, "basepoint") ~ "solar_basepoint",
    str_detect(x, "solar")                              ~ "solar_gen",
    str_detect(x, "load")  & str_detect(x, "forecast")  ~ "load_forecast",
    str_detect(x, "load")                               ~ "load",
    str_detect(x, "hydro")                              ~ "hydro",
    str_detect(x, "nuclear")                            ~ "nuclear",
    str_detect(x, "thermal|fossil|biomass")             ~ "thermal",
    str_detect(x, "interchange")                        ~ "net_interchange",
    TRUE                                                ~ x
  )
}

# 1b. Make dates the same type in every year
fix_dt <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (is.numeric(x)) return(as.POSIXct(x * 86400, origin = "1899-12-30", tz = "UTC"))
  parse_date_time(x, orders = c("mdy HM", "mdy HMS", "ymd HMS", "ymd HM"), tz = "UTC")
}

# 1c. Read one sheet using its real header row
read_bpa_sheet <- function(file, sheet) {
  raw <- read_excel(file, sheet = sheet, col_names = FALSE, col_types = "text", n_max = 50)
  hdr <- which(apply(raw, 1, function(r) {
    txt <- paste(r[!is.na(r)], collapse = " ")
    sum(!is.na(r)) >= 3 &
      str_detect(txt, regex("date", ignore_case = TRUE)) &
      str_detect(txt, regex("wind", ignore_case = TRUE))
  }))[1]
  if (is.na(hdr)) return(NULL)
  
  df <- read_excel(file, sheet = sheet, skip = hdr - 1)
  names(df) <- make.unique(std_name(names(df)))
  if (!"datetime" %in% names(df)) return(NULL)
  
  df %>%
    mutate(datetime = fix_dt(datetime),
           across(-datetime, ~ suppressWarnings(as.numeric(.x))),
           source = basename(file), sheet = sheet, .before = 1)
}

# 1d. Read and stack all files
bpa <- map_dfr(files, function(f) {
  map_dfr(excel_sheets(f), ~ read_bpa_sheet(f, .x))
})

# 1e. Fix 2007-2010: move the July-Dec columns (.1) under Jan-Jun
conv <- function(x) {
  as.POSIXct(ifelse(x > 1e6, x, (x - 25569) * 86400),
             origin = "1970-01-01", tz = "UTC")
}

block1 <- bpa %>%
  select(source, sheet, datetime,
         any_of(c("wind_gen", "load", "hydro", "thermal", "net_interchange")))

block2 <- bpa %>%
  filter(!is.na(datetime.1)) %>%
  transmute(source, sheet,
            datetime        = conv(datetime.1),
            wind_gen        = wind_gen.1,
            load            = load.1,
            hydro           = hydro.1,
            thermal         = thermal.1,
            net_interchange = net_interchange.1)

print(range(block2$datetime))   # CHECK: July-Dec dates in 2007-2010

bpa_fixed <- bind_rows(block1, block2) %>%
  arrange(datetime)

print(count(bpa_fixed, year = year(datetime)))   # CHECK: every full year ~105,000
print(range(bpa_fixed$datetime, na.rm = TRUE))   # first and last 5-min observation
print(nrow(bpa_fixed))                           # total 5-min observations

# save the 5-min data (gitignored: too big for GitHub, but handy locally)
write_csv(bpa_fixed, "results/tables/bpa_combined_5min.csv")

# 1f. Monthly averages: wind (target) + hydro, load (predictors)
#     Thermal dropped: no data Jun-Dec 2017 and a level break around 2017
bpa_monthly <- bpa_fixed %>%
  filter(!is.na(datetime)) %>%
  group_by(month = floor_date(datetime, "month")) %>%
  summarise(wind_mw  = mean(wind_gen, na.rm = TRUE),
            hydro_mw = mean(hydro,    na.rm = TRUE),
            load_mw  = mean(load,     na.rm = TRUE),
            n_obs    = n()) %>%
  filter(month < as.Date("2026-11-01"))   # drop Nov 2026: data stops Nov 5, partial month

write_csv(bpa_monthly, "results/tables/bpa_monthly.csv")


# ---- 2. Predictors: wind speed, gas price, installed capacity ----

# 2a. Wind speed: hourly airport data (PDT, DLS, ALW, YKM) -> monthly average
wind_raw <- bind_rows(
  read_csv("data/raw/PDT.csv",  na = c("M", ""), col_types = cols(.default = "c")),  # Oregon
  read_csv("data/raw/asos.csv", na = c("M", ""), col_types = cols(.default = "c"))   # Washington
)

wind_speed_monthly <- wind_raw %>%
  mutate(valid = ymd_hm(valid),            # turn the text timestamp into a date-time
         sknt  = as.numeric(sknt)) %>%     # wind speed as a number
  mutate(month = floor_date(valid, "month")) %>%
  group_by(station, month) %>%
  summarise(speed = mean(sknt, na.rm = TRUE), .groups = "drop") %>%   # each station's monthly mean
  group_by(month) %>%
  summarise(wind_speed_kt = mean(speed, na.rm = TRUE),
            n_stations    = n())                                       # stations with data that month

summary(wind_speed_monthly)   # CHECK: n_stations min and max = 4

# 2b. Natural gas: Henry Hub spot price (FRED MHHNGSP), monthly, $/MMBtu
gas_monthly <- read_csv("data/raw/MHHNGSP.csv") %>%
  rename(month = 1, gas_price = MHHNGSP) %>%               # first column is the date
  mutate(month = as.POSIXct(as.Date(month), tz = "UTC"),   # match the BPA month format
         gas_price = as.numeric(gas_price)) %>%
  filter(month >= as.POSIXct("2007-01-01", tz = "UTC"))

summary(gas_monthly)

# 2c. Installed wind capacity (EIA-860M generator inventory, Oct 2026)
eia_file <- list.files("data/raw", pattern = "generator", full.names = TRUE)[1]
eia_op   <- read_excel(eia_file, sheet = "Operating", skip = 2)   # row 3 = column names
eia_ret  <- read_excel(eia_file, sheet = "Retired",   skip = 2)

# keep only the columns we need, so the two sheets stack cleanly
pick <- function(df, ret_year, ret_month) {
  df %>% transmute(
    source = `Energy Source Code`,
    state  = `Plant State`,
    ba     = `Balancing Authority Code`,
    mw     = as.numeric(`Nameplate Capacity (MW)`),
    start  = make_date(as.numeric(`Operating Year`), as.numeric(`Operating Month`), 1),
    retire = make_date(as.numeric(ret_year), as.numeric(ret_month), 1))
}

wind_gens <- bind_rows(
  pick(eia_op,  2100, 1),                                            # still running: "retires" in 2100
  pick(eia_ret, eia_ret$`Retirement Year`, eia_ret$`Retirement Month`)
) %>%
  filter(source == "WND", state %in% c("OR", "WA"))                  # wind generators in OR + WA

nrow(wind_gens)   # CHECK: 80 wind generators

# for each month: add up MW of turbines that had started and not yet retired
months  <- seq(as.Date("2007-01-01"), as.Date("2026-10-01"), by = "month")
on_line <- function(m) wind_gens$start <= m & wind_gens$retire > m

capacity_monthly <- tibble(
  month       = as.POSIXct(months, tz = "UTC"),                      # same format as bpa_monthly
  cap_orwa_mw = sapply(months, function(m) sum(wind_gens$mw[on_line(m)], na.rm = TRUE)),
  cap_bpat_mw = sapply(months, function(m) sum(wind_gens$mw[on_line(m) & wind_gens$ba %in% "BPAT"], na.rm = TRUE))
)

summary(capacity_monthly)

# compare BPA-grid capacity vs all OR + WA capacity
p_cap <- capacity_monthly %>%
  pivot_longer(-month) %>%
  ggplot(aes(month, value, colour = name)) + geom_line() +
  labs(y = "Installed wind capacity (MW)", x = NULL, colour = NULL) + theme_minimal()
print(p_cap)
ggsave("results/figures/capacity_bpat_vs_orwa.png", p_cap, width = 7, height = 4)


# ---- 3. Combine into one monthly dataset ----
monthly <- bpa_monthly %>%
  left_join(wind_speed_monthly %>% select(month, wind_speed_kt), by = "month") %>%
  left_join(gas_monthly, by = "month") %>%
  left_join(capacity_monthly %>% select(month, cap_bpat_mw), by = "month") %>%
  select(-n_obs)

summary(monthly)   # CHECK: no NA's lines, 238 rows, cap_bpat_mw ~730 to ~3760
nrow(monthly)
write_csv(monthly, "results/tables/monthly_data.csv")


# ---- 4. Exploratory plots ----

# ---- 5. Models ----

# ---- 6. Cross-validation + Diebold–Mariano ----

# ---- 7. Final forecast ----