# =============================================================================

# ---- Setup and Imports ------------------------------------------------------

# ---- Run Variables ---------
in_file = "maindata.csv"
analyze_version = "V1.0.0"
out_dir = "analyze_NK V1.0.0"

# ---- Configuration ---------

#put stuff here

# ---- Setup WD and out ------
dir.create(out_dir)
dir.create(paste0(out_dir,"/001_Input Analyze"))
dir.create(paste0(out_dir,"/002_Study Level Output"))
dir.create(paste0(out_dir,"/003_Forrest Plot"))
dir.create(paste0(out_dir,"/004_Pooled Plot"))
dir.create(paste0(out_dir,"/005_Publication Bias"))
dir.create(paste0(out_dir,"/006_Summary"))
dir.create(paste0(out_dir,"/007_Additional"))

# ---- Data Setup -------------------------------------------------------------
# ---- Parse and describe ----
parser = read.csv(in_file, check.names = FALSE, na.strings = c("", "NA"), stringsAsFactors = FALSE)
print("Included Studes__________________")
print(unique(parser[[2]]))

# ---- Outcome Definitions ----


