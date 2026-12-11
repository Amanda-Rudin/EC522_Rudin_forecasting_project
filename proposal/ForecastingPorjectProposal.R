library(readxl); library(dplyr); library(purrr)
library(stringr); library(lubridate); library(readr); library(ggplot2)

folder <- "~/Desktop/Econ Classes/ec522/Forecasting-Project"
files  <- list.files(folder, pattern = "\\.xlsx?$", full.names = TRUE)
length(files)   # should be 20

# 1. Give matching columns the same name in every year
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

# 2. Make dates the same type in every year
fix_dt <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (is.numeric(x)) return(as.POSIXct(x * 86400, origin = "1899-12-30", tz = "UTC"))
  parse_date_time(x, orders = c("mdy HM", "mdy HMS", "ymd HMS", "ymd HM"), tz = "UTC")
}

# 3. Read one sheet using its real header row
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

# 4. Read and stack all files
bpa <- map_dfr(files, function(f) {
  map_dfr(excel_sheets(f), ~ read_bpa_sheet(f, .x))
})

# 5. Fix 2007-2010: move the July-Dec columns (.1) under Jan-Jun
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

write_csv(bpa_fixed, file.path(folder, "bpa_combined_5min.csv"))

# 6. Monthly form
bpa_monthly <- bpa_fixed %>%
  filter(!is.na(datetime)) %>%
  group_by(month = floor_date(datetime, "month")) %>%
  summarise(wind_mw = mean(wind_gen, na.rm = TRUE), n_obs = n())

write_csv(bpa_monthly, file.path(folder, "bpa_wind_monthly.csv"))
print(range(bpa_monthly$month))   # first and last month
print(nrow(bpa_monthly))          # number of monthly observations

# 7. Plot monthly series
p <- ggplot(bpa_monthly, aes(month, wind_mw)) +
  geom_line() +
  labs(title = "Average Monthly Wind Generation, BPA Balancing Authority",
       x = NULL, y = "Average generation (MW)") +
  theme_minimal()
print(p)