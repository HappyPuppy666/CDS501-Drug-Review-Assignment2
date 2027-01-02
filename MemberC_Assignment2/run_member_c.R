# Run from the GitHub repository root in RStudio.
# install.packages(c("readxl", "ranger"))  # once, if not installed
member_path <- if (file.exists("MemberC_Assignment2/R/01_shared_data_audit.R"))
  "MemberC_Assignment2" else "."
source(file.path(member_path, "R", "01_shared_data_audit.R"))
source(file.path(member_path, "R", "02_random_forest.R"))
source(file.path(member_path, "R", "03_member_c_evaluation.R"))
