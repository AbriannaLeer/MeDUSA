# *** Lipid Check -----------------------------------------------------
#' Run Lipid Check
#'
#' @description
#' A quality-control check for two endogenous reference lipids.
#' Each sample must contain one of the following features, depending on polarity
#' and matched within the chosen ppm alignment tolerance. Samples (rows) missing one
#' are removed.
#' Lipid     Formula        Adduct    Theoretical m/z   Likely species
#' PC 34:1   C42H82NO8P     |M+H|+    760.5851          PC(16:0/18:1)
#' PI 38:4   C47H83O13P     |M-H|-    885.5499          PI(18:0/20:4)
#' 
#' Both are highly abundant membrane phospholipids in mammalian cells, so their
#' absence suggests a failed injection, low sample input, or a processing error.
#' On the reference run (Orbitrap, 24,000 FWHM) they were measured with sub-1 ppm
#' error (+0.94 and -0.74 ppm). That confirms the molecular formulas, but without
#' MS/MS the acyl-chain composition and sn-positions are putative.
#'
#' @param input_mz_obj \cr
#'   DataFrame : Input MZ-Obj
#'
#' Dependencies : dplyr, ggpubr, ggplot2
#' @examples
#' lipid_sanity_check(input_mz_obj) # Run the filter
#' @return Returns an MZ-OBJ
#' @export
#' 

lipid_sanity_check <- function(input_mz_obj, meta, polarity, int_limit, ppm) {
  # pivot longer data frame
  df_check <- input_mz_obj %>%
    tidyr::pivot_longer(
      cols      = -mz,
      names_to  = "sample_name",
      values_to = "intensity"
    )
  
  # get target lipid m/z
  target_mz <- if (polarity == "pos") 760.5851 else 885.5499
  # plot title
  title_plot <- if (polarity == "pos") "PC 34:1" else "PI 38:4"
  
  # see if rows match
  get_matches <- function(target_mz, full_data, ppm) {
    matches <- full_data %>%
      mutate(ppm_error = abs(mz - target_mz) / target_mz * 1e6) %>%
      filter(ppm_error <= ppm)
    if(nrow(matches) == 0) return(NULL)
    return(matches)
  }
  
  lipids <- lapply(target_mz, get_matches, full_data = df_check, ppm = ppm)
  
  # match includes ppm error
  valid_lipids <- !sapply(lipids, is.null)
  
  # every sample is missing
  if (!any(valid_lipids)) {
    return(sort(unique(df_check$sample_name)))   
  }
  
  found_table <- bind_rows(lapply(which(valid_lipids), function(i) {
    hit <- lipids[[i]]
    data.frame(
      sample_name = hit$sample_name,
      found_mz  = hit$mz,
      intensity = hit$intensity,
      ppm_error = hit$ppm_error
    )
  })) %>%
    filter(intensity != 0, intensity >= int_limit) %>%
    slice_min(ppm_error, n = 1, by = sample_name, with_ties = FALSE)
  
  # add phenotypes column
  found_table <- found_table %>%
    left_join(meta %>% select(sample_name, phenotype), by = "sample_name")
  
  # get the missing samples from valid ones
  samples <- unique(df_check$sample_name)
  missing_samples <- sort(setdiff(samples, found_table$sample_name))
  
  # create lipid check plot
  plot_lipid(found_table, missing_samples, title_plot, polarity)
  
  # return missing samples from mz-obj
  return(missing_samples)
}

# *** Lipid Check Plot -----------------------------------------------------
#' Run Lipid Check Plot
#'
#' @description
#' The results during the lipid check will be visualized within a line plot. 
#' Plot: samples, intensity and ppm error & missingness shown
#' Rows are removed from mz-obj where lipids are not shown.
#'
#' @param input_mz_obj \cr
#'   DataFrame : Input MZ-Obj
#'
#' Dependencies : ggplot2, dplyr
#' @examples
#' lipid_check_plot(input_mz_obj) # Run the filter
#' @return Returns a bar plot
#' @export

plot_lipid <- function(table, missing, title_plot, polarity) {
  # create text to list missing samples under the plot
  missing_text <- if (length(missing) == 0) {
    "No missing samples"
  } else {
    paste(
      sapply(split(missing, ceiling(seq_along(missing) / 4)),
             paste, collapse = ", "),
      collapse = "\n"
    )
  }
  
  plot <- ggpubr::ggbarplot(table, "sample_name", "intensity", fill = "phenotype",
                              color = "phenotype", orientation = "horiz") +
    ggplot2::geom_text(aes(label = round(ppm_error, 3)), hjust = -0.2, size = 3, 
                       show.legend = FALSE) +
    ggplot2::labs(
      x     = "Samples",
      y     = "Intensity",
      title = paste0("Lipid Check ", title_plot),
      caption = paste("Samples missing lipid:", missing_text))
  
  local.save_plot(paste0("LipidCheck-", polarity))
}