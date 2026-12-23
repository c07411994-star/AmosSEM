# ==============================================================================
# AmosSEM: One-Click Build & Install Script for jamovi
# Run this script in R / RStudio inside the AmosSEM folder:
#   source("build_module.R")
# ==============================================================================

message("=== AmosSEM jamovi Module Builder ===")

# 1. Increase download timeout (the `node` package from repo.jamovi.org is large
#    and often exceeds R's default 60-second timeout)
old_timeout <- getOption("timeout")
options(timeout = max(600, if (is.numeric(old_timeout)) old_timeout else 60))
on.exit(options(timeout = old_timeout), add = TRUE)

# 2. Ensure jmvtools & lavaan are installed
if (!requireNamespace("jmvtools", quietly = TRUE)) {
    message("Installing jmvtools (and node) from jamovi repository...")
    install.packages(
        "jmvtools",
        repos = c("https://repo.jamovi.org", "https://cran.r-project.org"),
        dependencies = TRUE
    )
    if (!requireNamespace("jmvtools", quietly = TRUE)) {
        stop(paste(
            "Failed to install 'jmvtools' (likely due to a slow download of 'node').",
            "Try running again with: options(timeout = 1200);",
            "install.packages('jmvtools', repos = c('https://repo.jamovi.org', 'https://cran.r-project.org'))"
        ), call. = FALSE)
    }
}

if (!requireNamespace("lavaan", quietly = TRUE)) {
    message("Installing lavaan from CRAN...")
    install.packages("lavaan", repos = "https://cran.r-project.org")
}

# 2. Check jamovi installation path
message("Checking jamovi installation...")
jmvtools::check()

# 3. Regenerate headers & compile jamovi UI/results from YAML
message("Preparing AmosSEM module...")
jmvtools::prepare(home = ".")

# 4. Build .jmo package and install directly into jamovi
message("Building and installing AmosSEM into jamovi...")
jmvtools::install(home = ".")

message("=== Done! Restart or open jamovi and look for 'AmosSEM' on the top ribbon. ===")
