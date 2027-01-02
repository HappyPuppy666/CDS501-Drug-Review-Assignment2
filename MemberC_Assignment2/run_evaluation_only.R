# Recalculate metrics using existing predictions, without fitting any models.
member_path <- if (file.exists("MemberC_Assignment2/R/01_shared_data_audit.R"))
  "MemberC_Assignment2" else "."
source(file.path(member_path, "R", "01_shared_data_audit.R"))
source(file.path(member_path, "R", "03_member_c_evaluation.R"))
