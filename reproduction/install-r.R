# Install the R dependencies from the configured CRAN repository.
# r-packages.csv records the reference environment. An unpinned install can be newer.
pkgs <- read.csv("reproduction/r-packages.csv", stringsAsFactors = FALSE)$package
missing <- pkgs[!vapply(pkgs, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
