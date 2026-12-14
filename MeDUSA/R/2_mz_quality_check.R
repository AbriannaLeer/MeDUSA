# *** Quality Metrics -----------------------------------------------------
#' Run basic statictics over an mz_obj
#'
#' @description
#' The methods of single cell mass spectrometry have multiple challenges
#' associated with them, some of which may lead to a poor measurement that
#' does not accurately reflect the biological status of the sample. It is
#' recommended that these samples are removed from the data set. Before removal
#' from the data set, the entire data set can undergo a quality check. The user is
#' expected to be able to identify outliers from the data provided with the
#' mz_quality_metrics function. It is recommended that the user check the raw
#' files of identified outliers and confirm a likely poor measurement before
#' removing the file from the data set.
#'
#' MZ-OBJ Quality Metrics
#'
#' Get Statistical Mz Data\cr
#'
#' @param input_mz_obj \cr
#'   DataFrame : Input MZ-Obj
#' @param cores
#'   Integer: Can I has multithreading? (Requires parallel)
#'
#' Dependencies : dplyr
#' @examples
#' mz_quality_metrics(input_mz_obj) # Perform quality metrics
#' @return Returns a dataframe of samples by metrics
#' @export
mz_quality_metrics <- function(input_mz_obj, cores = 2) {
  no_mz <- dplyr::select(input_mz_obj, -mz)
  mz_metrics <- data.frame(
    name = colnames(no_mz),
    median_mz = numeric(length(no_mz)),
    min_mz = numeric(length(no_mz)),
    max_mz = numeric(length(no_mz)),
    n_peaks = numeric(length(no_mz)),
    peaks_1k = numeric(length(no_mz)),
    peaks_10k = numeric(length(no_mz)),
    peaks_100k = numeric(length(no_mz))
  )

  tryCatch(
    {
      cl <- local.export_thread_env(cores, environment())
      tmp <- pbapply::pbapply(no_mz, 2, cl = cl, function(pop_sum) {
        test <- input_mz_obj$mz[pop_sum > 0]
        mz_metrics[colnames(pop_sum), ] <- c(
          median_mz = median(test),
          min_mz = min(test),
          max_mz = max(test),
          n_peaks = length(test),
          peaks_1k = sum(pop_sum > 1000),
          peaks_10k = sum(pop_sum > 10000),
          peaks_100k = sum(pop_sum > 100000)
        )
      })
      mz_metrics[-1] <- t(tmp)
      return(data.frame(mz_metrics))
    },
    finally = {
      local.kill_threads(cl)
    }
  )
}


# *** Metrics Quality Plot All -----------------------------------------------------
#' MZ_METRICS plot all statistics
#'
#' @param mz_metrics \cr
#'   DataFrame : from "MeDUSA::mz_quality_metrics"
#' @param polarity \cr
#'   String : polarity set by user
#' @examples
#' mzmetrics_quality_plot_all(mz_metrics) # Plot all metrics
#' @return plots of all quality metrics
#' @export
mzmetrics_quality_plot_all <- function(mz_metrics, polarity) {
  for (f in colnames(mz_metrics[-1])) {
    mzmetrics_quality_plot(mz_metrics, f, polarity = polarity)
  }
}

# *** Metrics Quality Plot -----------------------------------------------------
#' MZ_METRICS plot a single statistic
#'
#' @description
#' Plot a single quality statistic;
#' @param mz_metrics \cr
#'   DataFrame : from "MeDUSA::mz_quality_metrics"
#' @param focus \cr
#'   String : which metric to plot:
#'     ( median_mz min_mz max_mz n_peaks peaks_1k peaks_10k peaks_100k )
#' @param title \cr
#'   String : title of plot; defaults to set to "focus"
#' @param plot_dim \cr
#'   c(Int,Int) : Dimensions of plot
#' Dependencies : ggplot2, ggpubr, dplyr, parallel
#' @param polarity \cr
#'   String : polarity set by user
#' @examples
#' mzmetrics_quality_plot(mz_metrics, "peaks_1k") # Plot all metrics
#' mzmetrics_quality_plot(mz_metrics, "n_peaks", title = "Custom_npeaks", plot_dim = c(10, 10))
#' # Plot n_peaks with a custom title and dimensions
#' @return plots of a provided quality metrics
#' @export
mzmetrics_quality_plot <- function(mz_metrics, focus, title = F, plot_dim = c(8, 8), polarity) {
  if (title == F) {
    title <- focus
  }

  ggpubr::ggbarplot(mz_metrics,
    x = "name", y = focus,
    title = title,
    fill = focus,
    color = focus,
    xlab = "Sample_Name",
    ylab = title
  ) +
    ggpubr::rotate(ylim = c(
      min(mz_metrics[[focus]][is.finite(mz_metrics[[focus]])]),
      max(mz_metrics[[focus]][is.finite(mz_metrics[[focus]])])
    )) +
    ggplot2::scale_x_discrete(
      label = sapply(strsplit(mz_metrics$name, "_"), function(x) paste(x[-2:-1], collapse = ".")),
      guide = ggplot2::guide_axis(n.dodge = 3)
    ) +
    ggplot2::theme(legend.position = "none", axis.text.y = ggplot2::element_text(size = ggplot2::rel(0.5)))

  local.save_plot(paste("QualityCheck", title, polarity, sep = "-"), dim = plot_dim)
}

# *** Metrics Quality Outliers -----------------------------------------------------
#' Calculate possible outliers for all samples and per phenotype 
#' 1.5 x IQR outlier calculation is used.
#'
#' @param qc \cr
#'   DataFrame : from "MeDUSA::mz_quality_metrics"
#' @param meta \cr
#'   DataFrame : metadata object"
#' @examples
#' mzmetrics_quality_outliers(qc, meta) # calculate outliers
#' @return qc staatistics and outlier list 
#' @export
mzmetrics_quality_outliers <- function(qc, meta, per_phenotype = FALSE, plot = TRUE) {
  # add outlier column to qc
  qc$outlier <- FALSE
  
  # add phenotype to the statistics table
  qc <- dplyr::left_join(qc, meta[c("sample_name", "phenotype")], by = c("name" = "sample_name"))
  
  metric_qc <- qc[, c("median_mz_10k", "n_peaks", "peaks_10k", "peaks_100k")]
  
  # calculate 1.5 x IQR statistics per metric
  for (metric in colnames(metric_qc)) {
    values <- qc[[metric]]
    q1 <- quantile(values, 0.25, na.rm = TRUE)
    q3 <- quantile(values, 0.75, na.rm = TRUE)
    iqr <- IQR(values, na.rm =TRUE)
    lower <- q1 - 1.5 * iqr
    upper <- q3 + 1.5 * iqr
    
    outlier <- values < lower | values > upper
    # change NA  to FALSE (no outlier)
    outlier[is.na(outlier)] <- FALSE
    # add outlier per sample for each metric to qc
    qc[[paste0(metric, "_outlier")]] <- outlier
    # at least one outlier for a metric 
    qc$outlier <- qc$outlier | outlier
    
    # print list of outliers for this metric
    out_list <- data.frame(name = qc$name, phenotype = qc$phenotype, value = values)[outlier, ]
    cat("\n--- Outliers:", metric, "---\n")
    if (nrow(out_list) > 0) {
      print(out_list, row.names = FALSE)
    } else {
      cat("  none\n\n")
    }
  }
  
  # create list of all outliers
  outliers <- qc[qc$outlier, ]
  
  # generate violin plots for all samples and for each phenotype
  if (plot) {
    mzmetrics_outlier_plot(qc, per_phenotype = per_phenotype)
  }
  
  list(qc = qc, outliers = outliers)
}

# *** Metrics Quality Outliers Plot---------------------------------------------
#' Plot the 1.5 x IQR statistics in violin plots
#'
#' @param qc \cr
#'   DataFrame : from "MeDUSA::mz_quality_metrics"
#' @examples
#' mzmetrics_outlier_plot(qc, per_phenotype = FALSE) # plot all metrics and outliers
#' @return violin plots
#' @export
mzmetrics_outlier_plot <- function(qc, per_phenotype = FALSE) {
  metrics <- c("median_mz_10k", "n_peaks", "peaks_10k", "peaks_100k")
  
  # long format: one row per sample x metric
  df <- tidyr::pivot_longer(qc[c("name", "phenotype", metrics)], dplyr::all_of(metrics),
                            names_to = "metric", values_to = "value")
  
  cat(" Generating violin plots...\n")
  
  # outlier hits in long format 
  hits <- tidyr::pivot_longer(qc[c("name", paste0(metrics, "_outlier"))],
                               -name, names_to = "metric", values_to = "is_out")
  hits$metric <- sub("_outlier$", "", hits$metric)
  
  df <- dplyr::left_join(df, hits, by = c("name", "metric"))
  
  # dot colour: phenotype, or "Outlier"
  df$point_col <- ifelse(df$is_out %in% TRUE, "Outlier", df$phenotype)
  phenos <- sort(unique(df$phenotype))
  pal <- c(stats::setNames(grDevices::hcl.colors(length(phenos), "Dark 3"), phenos),
           Outlier = "black")
  
  # create caption for outlier samples
  outliers <- unique(qc$outliers$name)
  outliers_text <- if (length(outliers) == 0) {
    "No outlier samples"
  } else {
    paste(
      sapply(split(outliers, ceiling(seq_along(outliers) / 4)),
             paste, collapse = ", "),
      collapse = "\n"
    )
  }
  
  p <- ggpubr::ggviolin(df, x = "metric", y = "value",
                        fill = "white",
                        facet.by = "metric", scales = "free", legend = "right",
                        title = paste("Violin plot - All samples"),
                        xlab = FALSE, ylab = FALSE) +
    ggplot2::geom_point(ggplot2::aes(color = point_col), size = 2, na.rm = TRUE,
                        position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 1)) +
    ggplot2::scale_color_manual(values = pal, name = "Phenotype") +
    ggplot2::labs(caption = paste("Outliers:", outliers_text)) +
    ggplot2::theme(strip.background = ggplot2::element_blank(),  
                   strip.text       = ggplot2::element_blank(),
                   panel.grid.major = element_blank(),
                   panel.grid.minor = element_blank(),
                   panel.border = element_blank(), 
                   axis.line = element_line(colour = "black"))
  local.save_plot("ViolinPlot")
  
  if(per_phenotype){
    cat(" Generating box plots...\n")
    p2 <- ggpubr::ggboxplot(df, x = "phenotype", y = "value",
                            fill = "phenotype", palette = unname(pal[phenos]), alpha = 0.4,
                            outlier.shape = NA,
                            facet.by = "metric", scales = "free", legend = "right",
                            title = paste("Boxplot per Phenotype"),
                            xlab = FALSE, ylab = FALSE) +
      ggplot2::geom_point(ggplot2::aes(color = point_col), size = 2, na.rm = TRUE,
                          position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 1)) +
      ggplot2::scale_color_manual(values = pal, name = "Phenotype") +
      ggplot2::guides(fill = "none") +
      ggplot2::theme(strip.background = ggplot2::element_blank(),
                     panel.grid.major = element_blank(),
                     panel.grid.minor = element_blank(),
                     panel.border = element_blank(), 
                     axis.line = element_line(colour = "black")) +
      ggpubr::rotate_x_text(45)
    local.save_plot("BoxPlot")
  }
  
  rm(df)
}

# *** Metrics Quality Metadata Check -----------------------------------------------------
#' Does the metadata seem ok
#' 
#' @description
#' The metadata file is used to filter the mz_obj to easily identify samples by phenotype,
#' type (i.e. blank/cell/media), filtered_out (blacklisting), or anything else that the user
#' chooses to differentiate samples by.
#' Metadata requirements are:
#'   Includes at least : data.frame(sample_name("character),
#'                                  type("character"),
#'                                  phenotype("character"),
#'                                  filtered_out("logical")),
#'                                  polarity("character")
#'   All mz_obj columns must be found in metadata$sample_name and vice-versa.
#'
#' @param input_mz_obj \cr
#'   DataFrame : Input MZ-Obj
#' @param meta \cr
#'   DataFrame : metadata object
#'   Dependencies : dplyr
#' @examples
#' mz_quality_meta_check(input_mz_obj, meta) # run meta checks
#' @return
#'   null (only errors if metadata mismatches sample data)
#' @export
mz_quality_meta_check <- function(input_mz_obj, meta) {
  # TODO: Having fewer underscores breaks future regex, needs hardening
  # example sample_name: B_20260318_1
  print("LOG: MeDUSA::mz_quality_meta_check: meta$sample_name currently expects the format '[phenotype]_[date]_[sampleNumber]'")
  .subset_check <- function(listA, listB, msg) {
    missing <- listA[!(listA %in% listB)]
    if (length(missing) > 0) {
      error <- append(error, paste0(msg, missing))
    }
    error
  }

  error <- list()

  # Many more can be expected for "good science", but these are the ones that absence will cause issue
  meta_columns_expected <- c(
    "sample_name",
    "sample_type",
    "phenotype",
    "filtered_out",
    "polarity"
  )


  error <- .subset_check(meta_columns_expected, colnames(meta), "MetaColumns missing: ")
  error <- .subset_check(meta$sample_name, colnames(input_mz_obj), "MetaSamples not in data: ")
  error <- .subset_check(colnames(dplyr::select(input_mz_obj, -mz)), meta$sample_name, "DataSamples not in meta: ")
  if (class(meta$filtered_out) != "logical") {
    error <- append("metadata$filtered_out column must be a logical (boolean)")
  }

  sample_diff <- nrow(meta) - ncol(dplyr::select(input_mz_obj, -mz))
  if (sample_diff != 0) {
    error <- append(paste0(sample_diff, ": more meta samples than data ones."), error)
  }

  if (length(error) > 0) {
    stop(paste0("ERROR: MeDUSA::mz_quality_meta_check: ", error, "\n"))
  }
}
