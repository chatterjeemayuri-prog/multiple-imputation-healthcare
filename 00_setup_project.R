# Parent directory where GitHub projects are stored
parent_dir <- "C:/Users/chatt/OneDrive/Documents/GitHub Files"

# Name of this project
project_name <- "multiple-imputation-healthcare"

# Full project path
project_dir <- file.path(parent_dir, project_name)

# Create the project directory if it does not already exist
if (!dir.exists(project_dir)) {
  dir.create(project_dir, recursive = TRUE)
}

# Set this directory as the working directory
setwd(project_dir)

# Check that R is using the correct working directory
getwd()

# ============================================================
# Create project directory structure
# ============================================================

folders <- c(
  "R",
  "data",
  "results",
  "figures",
  "report"
)

for (folder in folders) {
  if (!dir.exists(folder)) {
    dir.create(folder)
  }
}

# Check that the folders were created
list.dirs(recursive = FALSE)