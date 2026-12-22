# =====================================================================
# BDA400 Assignment 2. Antonio Yankov
# install_packages.R
# Run this once to install the packages for the technical analysis
# project. quantmod and TTR are the main ones. xts and zoo come with
# quantmod. ggplot2 and dplyr are for later stages.
# =====================================================================

packages <- c("quantmod", "TTR", "xts", "zoo", "ggplot2", "dplyr")

# Only install the ones I don't have yet
missing <- packages[!packages %in% rownames(installed.packages())]
if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}

# Load each one and print its version to show it worked
for (p in packages) {
  library(p, character.only = TRUE)
  cat(p, "version", as.character(packageVersion(p)), "\n")
}
