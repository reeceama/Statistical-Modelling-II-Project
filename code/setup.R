# Shared setup: run at the top of every script with source("code/setup.R")
# Open the project via Statistical-Modelling-II-Project.Rproj so paths work.

# Packages the group's code uses. If any are missing, this stops and prints the line to install them.
# Add any new package you use to this list.
packages <- c("dplyr", "ggplot2", "tidyr", "tidyverse", "lme4", "modelsummary")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) {
  stop(
    "Some packages are missing. Run this once in the console:\n",
    "install.packages(c(\"", paste(missing_packages, collapse = "\", \""), "\"))",
    call. = FALSE
  )
}

match_data  <- read.csv("data/ashford_matches.csv", stringsAsFactors = TRUE)
player_data <- read.csv("data/league_players.csv", stringsAsFactors = TRUE)

# Goalkeepers (GK) are the reference position in every model
player_data$position <- relevel(player_data$position, ref = "GK")

# Make sure every weekly outputs folder exists
for (wk in c("02", "03", "04", "05", "06", "08", "09", "10", "11")) {
  dir.create(file.path("outputs", paste0("week", wk)), recursive = TRUE, showWarnings = FALSE)
}
