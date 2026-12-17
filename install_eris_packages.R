# Dependency installation for the supplied ERIS R scripts.
packages <- c("shiny", "shinythemes", "readxl", "openxlsx", "ggplot2",
              "DT", "dplyr", "tidyr", "scales", "zip", "xml2",
              "CVXR", "clarabel", "patchwork")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
