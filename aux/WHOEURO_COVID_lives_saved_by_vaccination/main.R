library(here)
options(error = recover)

# OpenMP-based packages crash in the sandbox when trying to use shared memory.
# Force single-threaded execution to avoid SHM errors.
Sys.setenv(
  OMP_NUM_THREADS = 1,
  MKL_NUM_THREADS = 1
)

sensitivity <- "no"
source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "no_waning"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "no_waning_original_ve"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_prior_immunity"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_VE_low"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_VE_high"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_lag_short"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_lag_long"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_waning_short"
# source(here::here("Running_deaths_averted_report.R"))

# sensitivity <- "yes_waning_long"
# source(here::here("Running_deaths_averted_report.R"))


