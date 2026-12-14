### z_* written by ehetzel zz_* relied on others

local.dir_sep <- function() {
  if (.Platform$OS.type == "unix") {
    dir_sep <- "/" # Unix
  } else {
    dir_sep <- "\\" # Windows, note escape char
  }
  dir_sep
}

local.set_run_name <- function(csv_path = NULL) {
  default <- if (!is.null(csv_path)) {
    tools::file_path_sans_ext(basename(csv_path))
  } else {
    as.character(Sys.Date())
  }
  
  run_name <- if (interactive()) {
    readline(paste0("Enter run name for output folder (press Enter for '", default, "'): "))
  } else {
    "run"
  }
  if (trimws(run_name) == "") run_name <- default
  
  run_name <- gsub("[^A-Za-z0-9_.-]", "_", trimws(run_name))
  
  options(medusa.run_name = run_name)
  print(paste0("INFO: Output folder: output", local.dir_sep(), run_name))
  invisible(run_name)
}

local.output_dir <- function() {
  run_name <- getOption("medusa.run_name", default = "run")
  out <- paste0("output", local.dir_sep(), Sys.Date(), local.dir_sep(), run_name)
  dir.create(file.path(getwd(), out), showWarnings = FALSE, recursive = TRUE)
  out
}

# Show zeros requres full mzobjs
local.mz_log_removed_rows <- function(in_mz, out_mz, method) {
  mz_before <- nrow(as.data.frame(in_mz))
  mz_after <- nrow(as.data.frame(out_mz))
  mz_removed <- mz_before - mz_after

  print(paste0("INFO: ", method, ": Before Rows  : ", mz_before))
  print(paste0("INFO: ", method, ": After Rows   : ", mz_after))
  print(paste0("INFO: ", method, ": Dropped Rows : ", mz_removed))
  return(list("mz_before" = mz_before, "mz_after" = mz_after, "mz_removed" = mz_removed))
}

local.save_plot <- function(plot_name, output_dir = local.output_dir(), dim = c(8, 8), 
                            plot = ggplot2::last_plot()) {
  ggplot2::ggsave(
    filename = paste0(output_dir, local.dir_sep(), plot_name, ".png"),
    height = dim[1],
    width = dim[2]
  )
}

local.export_thread_env <- function(cores, env = environment()) {
  if (cores > 1) {
    cl <- parallel::makeCluster(cores, outfile = "")
    parallel::clusterExport(cl,
      varlist = ls(env),
      envir = env
    )
  } else {
    cl <- NULL
  }
  return(cl)
}

local.kill_threads <- function(cl = NULL) {
  tryCatch(parallel::stopCluster(cl),
    error = function(e) {
      print(paste("WARN: Thread kill error:", e))
    },
    finally = {
      print("INFO: Killing threads. May throw odd errors.")
      suppressWarnings(try(closeAllConnections(), silent = TRUE))
    }
  )
}

local.ensure_mz <- function(input_a, input_b, source) {
  if (nrow(input_a) != nrow(input_b)) {
    stop(paste0("ERROR: ", source, ": Dataframes have a different number of mz"))
  }
  if (sum(c(colnames(input_a), colnames(input_b)) == "mz")) {
    if (sum(colnames(input_b) == "mz")) {
      mz <- input_b$mz
      input_b <- dplyr::select(input_b, -mz)
    }
    if (sum(colnames(input_a) == "mz")) {
      mz <- input_a$mz
      input_a <- dplyr::select(input_a, -mz)
    }
  } else {
    stop(paste0("ERROR: ", source, ": neither input dataframes have column mz"))
  }
  list(
    mz = as.data.frame(mz),
    df_a = as.data.frame(input_a),
    df_b = as.data.frame(input_b)
  )
}
