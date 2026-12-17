## ============================================================================
## MeDUSA Pipeline — Run from CSV
## ============================================================================
## Usage:
##   1. Set RUN_STEP_* flags to control which steps to run vs load from checkpoint.
##   2. Run this entire script in R or RStudio, OR:
##      R console -> source("scripts/run_pipeline.R")
## ============================================================================

# =============================================================================
# Timer utilities

# =============================================================================
SCRIPT_NAME <- tryCatch(
  {
    args <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("^--file=", args, value = TRUE)
    if (length(file_arg) > 0) sub("^--file=", "", file_arg[1]) else "interactive"
  },
  error = function(e) "interactive"
)

PIPELINE_START <- Sys.time()

cat("============================================================\n")
cat("Script :", SCRIPT_NAME, "\n")
cat("Start  :", format(PIPELINE_START, "%Y-%m-%d %H:%M:%S"), "\n")
cat("============================================================\n")

runtime_log <- data.frame(
  stage = character(),
  runtime_sec = numeric(),
  stringsAsFactors = FALSE
)

stage_timer <- function(stage_name, expr) {
  start <- Sys.time()
  out <- eval.parent(substitute(expr))
  end <- Sys.time()

  elapsed <- as.numeric(difftime(end, start, units = "secs"))

  cat(sprintf("  [Runtime] %s: %.3f sec\n", stage_name, elapsed))

  runtime_row <- data.frame(
    stage = stage_name,
    runtime_sec = elapsed,
    stringsAsFactors = FALSE
  )

  assign(
    "runtime_log",
    rbind(get("runtime_log", envir = .GlobalEnv), runtime_row),
    envir = .GlobalEnv
  )

  out
}

# Memory usage reporter — prints current RSS in MB
mem_report <- function(label = "") {
  invisible(gc(verbose = FALSE, full = TRUE))
  used_mb <- sum(gc()[, 2])
  cat(sprintf("  [Memory] %s: %.0f MB R-managed\n", label, used_mb))
}

# Load the needed tools to load packages locally
if (!requireNamespace("pkgload", quietly = TRUE)) install.packages("pkgload")
pkgload::load_all("MeDUSA")

# Load other libraries
library(tidyr)
library(dplyr)
library(ggplot2)

# Memory and hardware limits to avoid OOM crashes
options(mc.cores = 2)
options(Ncpus = 2)
Sys.setenv(MC_CORES = 2)
Sys.setenv(OMP_NUM_THREADS = 2)
if (requireNamespace("future", quietly = TRUE)) {
  future::plan("multisession", workers = 2)
}

# =============================================================================
# CSV Files and polarity 
# =============================================================================

# Path to your CSV file (wide format: mz first column, sample_name columns and intensity values)
cat("Choose your CSV file")
CSV_FILE <- choose.files(caption = "Choose your CSV file", 
                         filters = matrix(c("CSV files", "*.csv")))

# create output folder name for run
local.set_run_name(CSV_FILE)

# Path to your metadata file (long format with columns: sample_name, sample_type, phenotype, filtered_out, polarity)
cat("Choose your metadata file")
METADATA <- choose.files(caption = "Choose your metadata file", 
                         filters = matrix(c("CSV files", "*.csv")))

# Polarity prefix to add to sample names ("pos" or "neg")
repeat {
  POLARITY <- tolower(trimws(readline("Enter the polarity [pos/neg]: ")))
  if (POLARITY %in% c("pos", "neg")) break
  cat("Invalid polarity. Enter 'pos' or 'neg'.\n")
}

# =============================================================================
# User input functions
# =============================================================================
ask_number <- function(prompt, default, min = 0) {
  repeat {
    input <- trimws(readline(paste0(prompt, " [press 'Enter' for default: ", default, "]: ")))
    if (input == "") return(default)
    x <- suppressWarnings(as.numeric(input))
    if (!is.na(x) && x >= min) return(x)
    cat("Invalid value. Try again.\n")
  }
}

ask_yes_no <- function(prompt, default = TRUE) {
  repeat {
    input <- tolower(trimws(readline(paste0(prompt, " [Y/n]? "))))
    if (input == "") return(default)
    if (input %in% c("y", "n")) return(input == "y")
    cat("Answer 'y' or 'n'.\n")
  }
}

# -----------------------------------------------------------------------------
# STEP SWITCHES
# TRUE  = run the step and save a checkpoint
# FALSE = skip the step and load its checkpoint from disk
# -----------------------------------------------------------------------------
RUN_STEP_0  <- TRUE
RUN_STEP_1 <- TRUE
RUN_STEP_2  <- TRUE
RUN_STEP_3  <- TRUE
RUN_STEP_4  <- TRUE
RUN_STEP_5 <- TRUE
RUN_STEP_6  <- TRUE
RUN_STEP_7  <- TRUE
RUN_STEP_8  <- TRUE
RUN_STEP_9 <- TRUE
# RUN_STEP_10 <- TRUE

# make sure every pipeline run in reproducible, same 'random values' 
RANDOM_SEED <- 1
set.seed(RANDOM_SEED)

# -----------------------------------------------------------------------------
# Optional subsampling
# -----------------------------------------------------------------------------
USE_SUBSAMPLE <- FALSE
SUBSAMPLE_PER_SAMPLE <- 25000
SUBSAMPLE_SEED <- 1

# =============================================================================
# Metadata filter on chosen polarity
# =============================================================================
metadata <- read.csv(METADATA, stringsAsFactors = FALSE)
if (any(!is.na(metadata$polarity))){
  metadata <- metadata[metadata$polarity == POLARITY, ]
} else {
  metadata$polarity[is.na(metadata$polarity)] <- POLARITY
}

# match metadata sample names to mz_obj columns (both get the polarity prefix!)
metadata$sample_name <- paste0(POLARITY, "_", metadata$sample_name)

# =============================================================================
# Choosing phenotypes for volcano comparison (exactly 2 phenotypes)
# =============================================================================
# PHENOTYPES <- unique(metadata$phenotype[metadata$sample_type != "blank"])
# PHENOTYPES_check <- tolower(PHENOTYPES)
# # Loop to choose phenotypes again
# chosen <- FALSE
# while (!chosen) {
#   cat("\nAvailable phenotypes: ", paste(PHENOTYPES, collapse = ", "), "\n")
#   PHENO_A <- tolower(readline(prompt = "Choose first phenotype for volcano: "))
#   PHENO_B <- tolower(readline(prompt = "Choose second phenotype for volcano: "))
#   # check phenotypes
#   if (!all(c(PHENO_A, PHENO_B) %in% PHENOTYPES_check)){
#     cat("One or both phenotypes are not present. Choose again from the list.")
#     next
#   }
#   if (PHENO_A == PHENO_B) {
#     cat("Choose two different phenotypes.\n")
#     next
#   }
#   PHENO_A <- toupper(PHENO_A)
#   PHENO_B <- toupper(PHENO_B)
#   cat("Your chosen phenotypes are ", PHENO_A, " and ", PHENO_B, "\n")
#   answer <- tolower(readline(prompt = "Continue with chosen phenotypes [y/n]? "))
#   if (answer == "y") {
#     chosen <- TRUE
#     } 
# }

# =============================================================================
# Checkpoint utilities
# =============================================================================
script_base <- tools::file_path_sans_ext(basename(SCRIPT_NAME))
data_base <- tools::file_path_sans_ext(basename(CSV_FILE))
run_id <- paste(script_base, data_base, sep = "__")

out_dir <- file.path("output", Sys.Date())
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

checkpoint_dir <- file.path(local.output_dir(), "checkpoints")
dir.create(checkpoint_dir, showWarnings = FALSE, recursive = TRUE)

checkpoint_path <- function(step_id) {
  file.path(checkpoint_dir, paste0(run_id, "_", step_id, ".rds"))
}

save_checkpoint <- function(step_id, var_names) {
  checkpoint_file <- checkpoint_path(step_id)

  # Only include variables that actually exist; silently drop NULL/missing ones
  existing <- var_names[vapply(var_names,
                               function(v) exists(v, envir = .GlobalEnv),
                               logical(1))]
  obj_list <- mget(existing, envir = .GlobalEnv, ifnotfound = list(NULL))
  names(obj_list) <- existing

  saveRDS(obj_list, checkpoint_file)
  cat("  [Checkpoint saved]", checkpoint_file, "\n")
}

load_checkpoint <- function(step_id) {
  checkpoint_file <- checkpoint_path(step_id)

  if (!file.exists(checkpoint_file)) {
    stop("Checkpoint not found: ", checkpoint_file)
  }

  obj_list <- readRDS(checkpoint_file)
  list2env(obj_list, envir = .GlobalEnv)

  cat("  [Checkpoint loaded]", checkpoint_file, "\n")
}

run_or_load_step <- function(step_id, stage_name, enabled, checkpoint_vars, expr) {
  if (enabled) {
    stage_timer(stage_name, expr)
    save_checkpoint(step_id, checkpoint_vars)
    gc(verbose = FALSE, full = TRUE)
    mem_report(paste("after", step_id))
  } else {
    cat("\n=== ", stage_name, " ===\n", sep = "")
    cat("  Step disabled. Loading checkpoint instead.\n")
    load_checkpoint(step_id)
    gc(verbose = FALSE, full = TRUE)
    mem_report(paste("loaded", step_id))
  }
}

# =============================================================================
# STEP 0: Load CSV and pivot to wide MZ-OBJ format
# =============================================================================
run_or_load_step(
  step_id = "step0",
  stage_name = "Step 0: Loading CSV and creating MZ-OBJ",
  enabled = RUN_STEP_0,
  checkpoint_vars = c("mz_obj", "metadata"),
  expr = {
    cat("\n=== Step 0: Loading CSV and creating MZ-OBJ ===\n")
    
    # sample names can start with a number, check.names = FALSE does not add an X
    raw_all <- read.csv(CSV_FILE, stringsAsFactors = FALSE, check.names = FALSE)
    # regex to only get expected sample name pattern '[phenotype]_[date]_[sampleNumber]'
    colnames(raw_all) <- gsub("^([^_]+_[^_]+_[^_.]+).*$", "\\1", colnames(raw_all))
    # change to long format (mz, sample_name, intensity)
    raw_all <- raw_all |>
      pivot_longer(
        cols      = -mz,
        names_to  = "sample_name",
        values_to = "intensity"
      )

    if (USE_SUBSAMPLE) {
      set.seed(SUBSAMPLE_SEED)
      raw <- raw_all |>
        dplyr::group_by(sample_name) |>
        dplyr::group_modify(~ .x[
          sample(
            seq_len(nrow(.x)),
            min(SUBSAMPLE_PER_SAMPLE, nrow(.x))
          ), ,
          drop = FALSE
        ]) |>
        dplyr::ungroup()
      rm(raw_all)
      gc(full = TRUE)
    } else {
      raw <- raw_all
      rm(raw_all)
      gc(full = TRUE)
    }
    
    # m/z rounding precision (decimals) before pivoting to wide format
    MZ_ROUND_DIGITS <- ask_number("Choose m/z rounding digits", 3)

    # Compress feature count by rounding mass values
    raw$mz <- round(raw$mz, MZ_ROUND_DIGITS)
    raw$sample_name <- paste0(POLARITY, "_", raw$sample_name)

    mz_obj <- raw |>
      select(mz, sample_name, intensity) |>
      pivot_wider(
        names_from = sample_name,
        values_from = intensity,
        values_fn = sum,
        values_fill = 0
      ) |>
      as.data.frame()

    # Drop raw, we only need mz_obj from here on
    rm(raw)
    gc(full = TRUE)

    cat(
      "  MZ-OBJ created:", nrow(mz_obj), "features x",
      ncol(mz_obj) - 1, "samples (rounded to", MZ_ROUND_DIGITS, "decimals)\n"
    )

    cat("  Metadata:", nrow(metadata), "samples\n")
    cat("  Types:", paste(unique(metadata$sample_type), collapse = ", "), "\n")
    cat("  Phenotypes:", paste(unique(metadata$phenotype), collapse = ", "), "\n")
  }
)

# =============================================================================
# STEP 1: Lipid Check
# =============================================================================
run_or_load_step(
  step_id = "step1",
  stage_name = "Step 1: Lipid Check",
  enabled = RUN_STEP_1,
  checkpoint_vars = c("mz_obj", "metadata"),
  expr = {
    cat("\n=== Step 1: Lipid Check ===\n")
    
    # user input ppm error
    PPM <- ask_number("Choose ppm error", 5, min = 1e-9)
    
    # intensity cut-off user input
    STEP1_INTENSITY <- ask_number("Choose intensity cut-off", 5000)
      
    cat("  INFO: Checking lipid...\n")
    # list of missing lipid in samples
    missing <- lipid_sanity_check(mz_obj, metadata, POLARITY, STEP1_INTENSITY, PPM)
    
    cat("\nSamples missing lipid:\n")
    out <- data.frame(index = integer(), value = numeric())
    for (i in seq_along(missing)){
      out <- rbind(out, data.frame(index = i, value = missing[1]))
    }
    cat(paste0(seq_along(missing), ":", missing), sep = "\n")
    cat("\nx:remove all samples\ny:remove none")
    
    confirm <- function(msg) {
      tolower(readline(paste0(msg, " Continue [y/n]?: "))) == "y"
    }
    
    # user choosing to remove samples or not
    repeat {
      remove <- trimws(readline("Choose sample number(s) to remove [e.g. 1 or 1,4,7 or x/y]: "))
      
      if (remove == "x") {
        if (!confirm("Option 'x' removes all samples.")) next
        to_remove <- missing
      } else if (remove == "y") {
        if (!confirm("Option 'y' removes no samples.")) next
        to_remove <- character(0)
      } else {
        idx <- suppressWarnings(as.numeric(strsplit(remove, ",")[[1]]))
        if (length(idx) == 0 || anyNA(idx) || !all(idx %in% out$index)) {
          cat("Invalid choice. Choose again.\n")
          next
        }
        to_remove <- missing[match(idx, out$index)]
      }
      break
    }
    
    if (length(to_remove) == 0) {
      cat("No samples removed.\n")
    } else {
      cat("Removing", length(to_remove), "sample(s):", paste(to_remove, collapse = ", "), "\n")
      mz_obj   <- mz_obj[, !names(mz_obj) %in% to_remove, drop = FALSE]
      metadata <- metadata[!metadata$sample_name %in% to_remove, ]
    }

    cat("  After lipid check:", nrow(mz_obj), "features x", ncol(mz_obj) -1,
        "samples remaining\n")
    
    rm(out)
  }
)

# =============================================================================
# STEP 2: Quality Check
# =============================================================================
run_or_load_step(
  step_id = "step2",
  stage_name = "Step 2: Quality Check",
  enabled = RUN_STEP_2,
  checkpoint_vars = c("mz_obj", "metadata", "qc", "qc_result"),
  expr = {
    cat("\n=== Step 2: Quality Check ===\n")
    
    mz_quality_meta_check(mz_obj, metadata)
    qc <- mz_quality_metrics(mz_obj, cores = 2)
    mzmetrics_quality_plot_all(qc, polarity = POLARITY)
    
    # peaks with intensity > 10k 
    df_filter <- mz_obj[, -1] # without mz column
    df_filter[df_filter <= 10000] <- NA # intensities smaller then 10k are NA
    qc$median_mz_10k <- apply(df_filter, 2, function(x) median(mz_obj$mz[!is.na(x)])) 
    print(head(qc))
    
    # optional outlier boxplots per phenotype
    PERPHENOTYPE <- ask_yes_no("Make outlier boxplots per phenotype [press 'Enter' for default: 'y']")
    
    # outlier calculation + violin plots 
    qc_result <- mzmetrics_quality_outliers(qc, metadata, per_phenotype = PERPHENOTYPE)
    
    # *other future plots with calculated outliers*
    # mzmetrics_quality_outlier_plot(qc_result$qc, metadata, POLARITY)
    
    # optional: remove outliers
    outliers <- unique(qc_result$outliers$name)
    if (length(outliers) == 0) {
      cat("  No outliers found.\n")
    } else {
      cat("  Outliers found:", paste(outliers, collapse = ", "), "\n")
      if (ask_yes_no("Remove outliers", default = FALSE)) {
        cat("  Removing", length(outliers), "outlier sample(s).\n")
        mz_obj   <- mz_obj[, !colnames(mz_obj) %in% outliers, drop = FALSE]
        metadata <- metadata[!metadata$sample_name %in% outliers, ]
      } else {
        cat("  No outliers removed.\n")
      }
    }
    
    rm(df_filter)
  }
)

# =============================================================================
# STEP 3: Blank Subtraction
# =============================================================================
run_or_load_step(
  step_id = "step3",
  stage_name = "Step 3: Blank Subtraction",
  enabled = RUN_STEP_3,
  checkpoint_vars = c("mz_obj", "metadata", "qc"),
  expr = {
    cat("\n=== Step 3: Blank Subtraction ===\n")

    sample_mz <- mztools_filter(mz_obj, metadata, "blank", "sample_type", exclude = TRUE)
    blank_mz  <- mztools_filter(mz_obj, metadata, "blank", "sample_type", exclude = FALSE)

    if (ncol(blank_mz) > 1) {
      # blank subtraction threshold 
      BLANK_THRES <- ask_number("Choose blank subtraction threshold", 3, min = 1e-9)
      mz_obj <- mz_subtraction(sample_mz, blank_mz, threshold = BLANK_THRES)
      cat("  After subtraction:", nrow(mz_obj), "features remaining\n")
    } else {
      cat("  No blanks found, skipping subtraction\n")
      mz_obj <- sample_mz
    }
    
    rm(sample_mz, blank_mz)
    gc(full = TRUE)
  }
)

# =============================================================================
# STEP 4: Mass Defect Filter
# =============================================================================
run_or_load_step(
  step_id = "step4",
  stage_name = "Step 4: Mass Defect Filter",
  enabled = RUN_STEP_4,
  checkpoint_vars = c("mz_obj", "metadata", "qc"),
  expr = {
    cat("\n=== Step 4: Mass Defect Filter ===\n")
    mz_obj <- mz_mass_defect(mz_obj, polarity = POLARITY)
    cat("  After mass defect:", nrow(mz_obj), "features remaining\n")
  }
)

# =============================================================================
# STEP 5: CoV Filter
# =============================================================================
run_or_load_step(
  step_id = "step5",
  stage_name = "Step 5: CoV Filter",
  enabled = RUN_STEP_5,
  checkpoint_vars = c("mz_obj", "metadata", "qc"),
  expr = {
    cat("\n=== Step 5: CoV Filter ===\n")
    
    CV_MIN_SAMPLES <- ask_number("Choose minimum % of samples with intensity > 0", 10)
    CV_THRES       <- ask_number("Choose CV threshold (%)", 50)
    CV_PRESENCE    <- ask_number("Choose presence threshold (%)", 10, min = CV_MIN_SAMPLES)
    CV_PLOT        <- ask_yes_no("Plot CV and presence per m/z [press 'Enter' for default: 'y']")
    
    mz_obj <- mz_filter_cv(mz_obj,
                           min_samples        = CV_MIN_SAMPLES,
                           threshold_cv       = CV_THRES,
                           threshold_presence = CV_PRESENCE,
                           plot               = CV_PLOT)
  }
)

# =============================================================================
# STEP 6: Isotope Tagging
# =============================================================================
run_or_load_step(
  step_id = "step6",
  stage_name = "Step 6: Isotope Tagging",
  enabled = RUN_STEP_6,
  checkpoint_vars = c("mz_obj", "metadata", "qc", "isotopes"),
  expr = {
    cat("\n=== Step 6: Isotope Tagging ===\n")
    ISO_TARGET  <- ask_number("Choose isotope mass difference (e.g. 1.0034 for 13C)", 1.0034, min = 1e-9)
    ISO_ITER    <- ask_number("Choose max number of isotope steps (M+n)", 5, min = 1)
    ISO_TOL_PPM <- ask_number("Choose isotope mass tolerance in ppm", 5, min = 1e-9)
    
    isotopes <- mz_tag_isotope_hunter(mz_obj,
                                      iso_target = ISO_TARGET,
                                      iso_iter   = ISO_ITER,
                                      tol_ppm    = ISO_TOL_PPM / 1e6)
    cat("  Isotope groups found:", length(isotopes), "\n")
  }
)

# =============================================================================
# STEP 7: Noise Filtering — STRICTER NOW, runs before heavy step 8
# =============================================================================
run_or_load_step(
  step_id = "step7",
  stage_name = "Step 7: Noise Filtering (blacklist, missingness, intensity)",
  enabled = RUN_STEP_7,
  checkpoint_vars = c("mz_obj", "metadata", "qc", "isotopes"),
  expr = {
    cat("\n=== Step 7: Filtering (blacklist, missingness, intensity) ===\n")
    # minimum intensity threshold
    #   Package default: positive mode 5000, negative mode 2000
    STEP7_MIN_INTENSITY     <- ask_number("Choose minimum intensity", if (POLARITY == "pos") 5000 else 2000)
    
    # missingness threshold - package default 0.1
    STEP7_MISSINGNESS_THRES <- ask_number("Choose missingness threshold", 0.1)
    
    cat("  Using min_intensity =", STEP7_MIN_INTENSITY,
        ", missingness_threshold =", STEP7_MISSINGNESS_THRES, "\n")

    min_intensity <- STEP7_MIN_INTENSITY
    missingness_threshold <- STEP7_MISSINGNESS_THRES
    
    # optional blacklist: NULL = skip, TRUE = package blacklist, or your own list
    blacklist <- NULL
    if (!is.null(blacklist)) {
      repeat {
        input <- trimws(readline("Choose blacklist tolerance in ppm [press 'Enter' for default: 5]: "))
        if (input == "") input <- "5"
        
        BLACKLIST_PPM <- suppressWarnings(as.numeric(input))
        if (!is.na(BLACKLIST_PPM) && BLACKLIST_PPM > 0) break
        
        cat("Tolerance is invalid. Try again.\n")
      }
      tolerance <- BLACKLIST_PPM / 1e6
      
      if (isTRUE(blacklist)) {
        mz_obj <- mz_filter_blacklist(mz_obj, tolerance = tolerance)
      } else {
        mz_obj <- mz_filter_blacklist(mz_obj, blacklist = blacklist, tolerance = tolerance)
      }
    }
  }
)

# =============================================================================
# STEP 8: Post-Processing (imputation, normalization, log2)
# =============================================================================
run_or_load_step(
  step_id = "step8",
  stage_name = "Step 8: Post-Processing",
  enabled = RUN_STEP_8,
  checkpoint_vars = c("metadata", "mzLong", "mzLog"),
  expr = {
    cat("\n=== Step 8: Post-Processing ===\n")

    # Free large upstream objects we no longer need in this step
    # if (exists("isotopes",   envir = .GlobalEnv)) rm("isotopes",   envir = .GlobalEnv)
    if (exists("qc", envir = .GlobalEnv)) rm("qc", envir = .GlobalEnv)
    gc(full = TRUE)
    mem_report("before post-processing")

    metadata <- metadata[metadata$sample_type != "blank", ]
    
    # reset seed so imputation gives identical results even when earlier steps are loaded from checkpoint
    set.seed(RANDOM_SEED) 
    
    # imputation noise range (high/low)
    STEP8_LOW_NOISE  <- ask_number("Choose low noise level", 10)
    STEP8_HIGH_NOISE <- ask_number("Choose high noise level", if (POLARITY == "pos") 1000 else 500,
                                   min = STEP8_LOW_NOISE + 1e-9)
    
    mz_obj <- mz_post_imputation(mz_obj, low_noise = STEP8_LOW_NOISE, high_noise = STEP8_HIGH_NOISE)
    
    NORM_PLOT <- ask_yes_no("Plot post-normalization results [press 'Enter' for default: 'n']", default = FALSE)
    mz_obj <- mz_post_normalization(mz_obj, metadata, plot = NORM_PLOT, polarity = POLARITY)
    
    mzLog <- mz_post_log(mz_obj)
    
    LONG_PLOT <- ask_yes_no("Plot pivot-longer results [press 'Enter' for default: 'y']", default = TRUE)
    mzLong <- mz_post_pivot_longer(mzLog, plot = LONG_PLOT, polarity = POLARITY)

    cat("  mzLog:",  nrow(mzLog),  "features x", ncol(mzLog) - 1, "samples\n")
    cat("  mzLong:", nrow(mzLong), "rows\n")

    # Drop the (now redundant) wide pre-normalization matrix
    rm(mz_obj)
    
    # Drop unnecessary df (create again with mzLog)
    rm(mzLong) 
    
    # save filtered file (mzLog) in output folder
    cat("  Filtered data saved to output folder `result_medusa.csv`\n")
    write.csv(mzLog, file.path(local.output_dir(), "result_medusa.csv"), row.names = FALSE)
  i
    gc(full = TRUE)
  }
)

# =============================================================================
# STEP 9: PCA Analysis
# =============================================================================
run_or_load_step(
  step_id = "step9",
  stage_name = "Step 9: PCA Analysis",
  enabled = RUN_STEP_9,
  checkpoint_vars = c("metadata", "mzLog", "welch", "fold", "volcano"),
  expr = {
    cat("\n=== Step 9: PCA Analysis ===\n")

    # phenoA_data <- mztools_filter(mzLog, metadata, PHENO_A)
    # phenoB_data <- mztools_filter(mzLog, metadata, PHENO_B)
    
    # PCA all features
    mzlog_analysis_pca(mzLog, metadata, plot_title = "PCA_All_Features", polarity = POLARITY, biplot = FALSE, 
                       loading = FALSE)
    
    # Welch t-test & PCA on significant features
    # welch <- mzlog_analysis_welch(phenoA_data, phenoB_data, cores = 2)
    # cat("  Significant features (Welch):", sum(welch$p_05), "\n")
    # mzlog_analysis_pca(mzLog[welch$p_05, ], metadata, plot_title = "PCA_Welch", polarity = POLARITY, biplot = TRUE, 
    #                    loading = TRUE)

    # Fold change
    # fold <- mzlog_analysis_fold(phenoA_data, phenoB_data)

    # Volcano plot & PCA on volcano hits
    # volcano <- plot_volcano(welch, fold, title = paste("VolcanoPlot", polarity = POLARITY, sep = "-"))
    # mzlog_analysis_pca(mzLog[volcano$diff != "NONE", ], metadata, plot_title = "PCA_Volcano", polarity = POLARITY, biplot = TRUE,
    #                    loading = TRUE)
    # 
    # rm(phenoA_data, phenoB_data)
    gc(full = TRUE)
  }
)

# =============================================================================
# STEP 10: Compound Identification
# =============================================================================
# run_or_load_step(
#   step_id = "step10",
#   stage_name = "Step 10: Compound Identification",
#   enabled = RUN_STEP_10,
#   checkpoint_vars = c(
#     "metadata", "mzLog",
#     "welch", "fold", "volcano", "sig_mz", "hmdb_hits", "lipid_hits"
#   ),
#   expr = {
#     cat("\n=== Step 10: Compound Identification ===\n")
# 
#     sig_mz <- welch[which(welch$p_05), "mz", drop = FALSE]
#     sig_mz$mz <- as.numeric(sig_mz$mz)
#     sig_mz <- sig_mz[is.finite(sig_mz$mz), , drop = FALSE]
# 
#     if (nrow(sig_mz) > 0) {
#       cat("  Identifying", nrow(sig_mz), "features...\n")
# 
#       hmdb_hits  <- identify_hmdb(sig_mz$mz, adducts = c("M+H", "M+Na"))
#       lipid_hits <- identify_lipids(sig_mz$mz, adducts = c("M+H", "M+Na"))
# 
#       cat("  HMDB hits:",  nrow(hmdb_hits),  "\n")
#       cat("  Lipid hits:", nrow(lipid_hits), "\n")
# 
#       write.csv(hmdb_hits,  file.path(local.output_dir(), "hmdb_hits.csv"),  row.names = FALSE)
#       write.csv(lipid_hits, file.path(local.output_dir(), "lipid_hits.csv"), row.names = FALSE)
# 
#       cat("  Results saved to", local.output_dir(), "\n")
#     } else {
#       hmdb_hits  <- data.frame()
#       lipid_hits <- data.frame()
#       cat("  No significant features found for identification.\n")
#     }
#   }
# )

cat("\n=== Pipeline complete! ===\n")

PIPELINE_END <- Sys.time()
TOTAL_RUNTIME <- as.numeric(difftime(PIPELINE_END, PIPELINE_START, units = "secs"))

cat("\n============================================================\n")
cat("Script :", SCRIPT_NAME, "\n")
cat("End    :", format(PIPELINE_END, "%Y-%m-%d %H:%M:%S"), "\n")
cat(sprintf("Total runtime : %.3f sec\n", TOTAL_RUNTIME))
cat("============================================================\n")

# =============================================================================
# Export runtime table + visualization
# =============================================================================
source("scripts/runtime_report.R")