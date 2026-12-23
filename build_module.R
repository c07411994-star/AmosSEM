# ==============================================================================
# AmosSEM: One-Click Build & Install Script for jamovi
# Run this script in R / RStudio inside the AmosSEM folder:
#   source("build_module.R")
# ==============================================================================

if (!file.exists("DESCRIPTION") || !dir.exists("jamovi")) {
    stop("Please run source('build_module.R') from inside the AmosSEM folder (containing DESCRIPTION and jamovi/).", call. = FALSE)
}

desc_lines <- readLines("DESCRIPTION", warn = FALSE)
ver_line <- desc_lines[grepl("^Version:", desc_lines)]
pkg_ver <- if (length(ver_line) > 0L) trimws(sub("^Version:", "", ver_line[1L])) else "unknown"
message("=== AmosSEM v", pkg_ver, " jamovi Module Builder ===")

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

# 3. Clean stale build/ artifacts so previous versions never linger
if (dir.exists("build")) {
    message("Cleaning previous build/ cache...")
    unlink("build", recursive = TRUE)
}

# 4. Check jamovi installation path
message("Checking jamovi installation...")
chk_status <- jmvtools::check()
if (is.numeric(chk_status) && length(chk_status) == 1L && chk_status != 0L) {
    stop("jmvtools::check() failed (exit code ", chk_status, "). Ensure jamovi is installed in /Applications (macOS) or Program Files (Windows).", call. = FALSE)
}

# 5. Regenerate headers & compile jamovi UI/results from YAML
message("Preparing AmosSEM module...")
prep_status <- jmvtools::prepare(pkg = ".")
if (is.numeric(prep_status) && length(prep_status) == 1L && prep_status != 0L) {
    stop("jmvtools::prepare(pkg = '.') failed (exit code ", prep_status, "). See compiler output above.", call. = FALSE)
}

# 6. Build .jmo package and install directly into jamovi
message("Building and installing AmosSEM into jamovi...")
inst_status <- jmvtools::install(pkg = ".")
if (is.numeric(inst_status) && length(inst_status) == 1L && inst_status != 0L) {
    stop("jmvtools::install(pkg = '.') failed (exit code ", inst_status, "). See compiler output above.", call. = FALSE)
}

message("=== Done! AmosSEM v", pkg_ver, " installed. Restart or open jamovi and look for 'AmosSEM' on the top ribbon. ===")
