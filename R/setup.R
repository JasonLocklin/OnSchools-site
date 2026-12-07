# What every script and page of the site shares: the brand's colours (R/brand.R) and the data's helpers (R/data.R). Scripts run in
# the site's folder; while Quarto renders a page, QUARTO_PROJECT_ROOT names it.
site_root <- Sys.getenv("QUARTO_PROJECT_ROOT", ".")
source(file.path(site_root, "R", "brand.R"))
source(file.path(site_root, "R", "data.R"))
