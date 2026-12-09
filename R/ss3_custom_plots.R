generate_DPIRD_plots <- function(replist, output_dir) {
  
  dpird_dir <- file.path(output_dir, "DPIRD_plots")
  if (!dir.exists(dpird_dir)) dir.create(dpird_dir, recursive = TRUE, showWarnings = FALSE)
  
  if (!"package:ggplot2" %in% search()) suppressPackageStartupMessages(library(ggplot2))
  
  end_year <- replist$endyr
  
  target_theme <- theme_bw(base_family = "Arial") +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 20),
      plot.subtitle = element_text(hjust = 0.5, size = 16),
      axis.title = element_text(face = "bold", size = 18),
      axis.text = element_text(size = 16, colour = "black"),
      legend.title = element_text(face = "bold", size = 18),
      legend.text = element_text(size = 16),
      axis.ticks.length = unit(-0.2, "cm"),
      axis.text.x = element_text(margin = margin(t = 10)),
      axis.text.y = element_text(margin = margin(r = 10), hjust = 1),
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 1),
      panel.grid.major.y = element_line(colour = "grey70", linetype = "dotted", linewidth = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(15, 15, 15, 15)
    )
  
  dq <- replist$derived_quants
  bratio_rows <- grep("^Bratio_\\d+$", rownames(dq))
  
  if (length(bratio_rows) > 0) {
    df <- dq[bratio_rows, ]
    df$Label <- rownames(df)
    df$Year <- as.numeric(sub("Bratio_", "", df$Label))
    df <- df[order(df$Year), ]
    
    df$lo_95 <- pmax(0, df$Value - 1.96 * df$StdDev)
    df$hi_95 <- df$Value + 1.96 * df$StdDev
    z_60 <- qnorm(0.8) 
    df$lo_60 <- pmax(0, df$Value - z_60 * df$StdDev)
    df$hi_60 <- df$Value + z_60 * df$StdDev
    
    df_hist <- df[df$Year <= end_year, ]
    df_fore <- df[df$Year >= end_year, ]
    
    p_dep <- ggplot(data = df, aes(x = Year, y = Value)) +
      geom_hline(yintercept = 0.4, linetype = "dashed", colour = "darkgreen", linewidth = 0.7) + 
      annotate("text", x = min(df$Year), y = 0.4, label = "Target (0.4)", hjust = 0, vjust = -0.8, colour = "darkgreen", size = 6, fontface = "bold") +
      geom_hline(yintercept = 0.3, linetype = "dashed", colour = "orange", linewidth = 0.7) + 
      annotate("text", x = min(df$Year), y = 0.3, label = "Threshold (0.3)", hjust = 0, vjust = -0.8, colour = "orange", size = 6, fontface = "bold") +
      geom_hline(yintercept = 0.2, linetype = "dashed", colour = "red", linewidth = 0.7) + 
      annotate("text", x = min(df$Year), y = 0.2, label = "Limit (0.2)", hjust = 0, vjust = -0.8, colour = "red", size = 6, fontface = "bold") +
      
      geom_ribbon(data = df_hist, aes(ymin = lo_95, ymax = hi_95), fill = "grey80", alpha = 0.6) +
      geom_ribbon(data = df_hist, aes(ymin = lo_60, ymax = hi_60), fill = "grey60", alpha = 0.6) +
      
      geom_ribbon(data = df_fore, aes(ymin = lo_95, ymax = hi_95), fill = "grey95", alpha = 0.6) +
      geom_ribbon(data = df_fore, aes(ymin = lo_60, ymax = hi_60), fill = "grey85", alpha = 0.6) +
      
      geom_line(data = df_hist, linewidth = 1.2, colour = "black", linetype = "solid") +
      geom_point(data = df_fore, colour = "black", size = 2) +
      
      scale_y_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA), sec.axis = dup_axis(labels = NULL, name = NULL)) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 10), sec.axis = dup_axis(labels = NULL, name = NULL)) +
      labs(y = "Fraction of unfished spawning biomass", x = "Year") +
      target_theme
    
    ggsave(filename = file.path(dpird_dir, "Depletion_DPIRD_with_intervals.png"), plot = p_dep, width = 9, height = 6, dpi = 300)
  } else {
    warning("DPIRD Plot: No Bratio_YEAR derived quantities found.")
  }
  
  f_rows <- grep("^F_\\d+$", rownames(dq))
  
  if (length(f_rows) > 0) {
    df_f <- dq[f_rows, ]
    df_f$Label <- rownames(df_f)
    df_f$Year <- as.numeric(sub("F_", "", df_f$Label))
    df_f <- df_f[order(df_f$Year), ]
    
    df_f$lo_95 <- pmax(0, df_f$Value - 1.96 * df_f$StdDev)
    df_f$hi_95 <- df_f$Value + 1.96 * df_f$StdDev
    z_60 <- qnorm(0.8) 
    df_f$lo_60 <- pmax(0, df_f$Value - z_60 * df_f$StdDev)
    df_f$hi_60 <- df_f$Value + z_60 * df_f$StdDev
    
    df_f_hist <- df_f[df_f$Year <= end_year, ]
    df_f_fore <- df_f[df_f$Year >= end_year, ]
    
    NatM <- NA
    m_match <- grep("NatM", replist$parameters$Label)
    if (length(m_match) > 0) {
      NatM <- replist$parameters$Value[m_match[1]]
    }
    
    p_f <- ggplot(data = df_f, aes(x = Year, y = Value))
    
    if (!is.na(NatM)) {
      F_targ <- (2/3) * NatM
      F_thresh <- NatM
      F_lim <- 1.5 * NatM
      
      p_f <- p_f +
        geom_hline(yintercept = F_targ, linetype = "dashed", colour = "darkgreen", linewidth = 0.7) + 
        annotate("text", x = min(df_f$Year), y = F_targ, label = paste0("Target (", round(F_targ, 3), ")"), 
                 hjust = 0, vjust = -0.8, colour = "darkgreen", size = 6, fontface = "bold") +
        geom_hline(yintercept = F_thresh, linetype = "dashed", colour = "orange", linewidth = 0.7) + 
        annotate("text", x = min(df_f$Year), y = F_thresh, label = paste0("Threshold (", round(F_thresh, 3), ")"), 
                 hjust = 0, vjust = -0.8, colour = "orange", size = 6, fontface = "bold") +
        geom_hline(yintercept = F_lim, linetype = "dashed", colour = "red", linewidth = 0.7) + 
        annotate("text", x = min(df_f$Year), y = F_lim, label = paste0("Limit (", round(F_lim, 3), ")"), 
                 hjust = 0, vjust = -0.8, colour = "red", size = 6, fontface = "bold")
    } else {
      warning("DPIRD Plot: Could not find Natural Mortality parameter to calculate F reference points.")
    }
    
    p_f <- p_f +
      geom_ribbon(data = df_f_hist, aes(ymin = lo_95, ymax = hi_95), fill = "grey80", alpha = 0.6) +
      geom_ribbon(data = df_f_hist, aes(ymin = lo_60, ymax = hi_60), fill = "grey60", alpha = 0.6) +
      geom_ribbon(data = df_f_fore, aes(ymin = lo_95, ymax = hi_95), fill = "grey95", alpha = 0.6) +
      geom_ribbon(data = df_f_fore, aes(ymin = lo_60, ymax = hi_60), fill = "grey85", alpha = 0.6) +
      geom_line(data = df_f_hist, linewidth = 1.2, colour = "black", linetype = "solid") +
      
      geom_point(data = df_f_fore, colour = "black", size = 2) +
      
      scale_y_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA), sec.axis = dup_axis(labels = NULL, name = NULL)) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 10), sec.axis = dup_axis(labels = NULL, name = NULL)) +
      labs(y = "Summary Fishing mortality", x = "Year") +
      target_theme
    
    ggsave(filename = file.path(dpird_dir, "F_value_DPIRD_with_intervals.png"), plot = p_f, width = 9, height = 6, dpi = 300)
    message(paste("DPIRD Plots generated in:", dpird_dir))
    
  } else {
    warning("DPIRD Plot: No F_YEAR derived quantities found.")
  }
}


# CUSTOM RAR PLOTS: Replot data availability, comp, and residual plots
generate_custom_RAR_plots <- function(replist, output_dir) {
  
  # All custom plots will go into this single subfolder
  custom_dir <- file.path(output_dir, "custom_plots")
  dir.create(custom_dir, showWarnings = FALSE, recursive = TRUE)
  
  # 1. Data Availability Plot
  tryCatch({
    r4ss::SS_plots(replist,
                   plot = 24,
                   dir = output_dir, 
                   printfolder = "custom_plots",
                   png = TRUE,
                   html = FALSE,
                   pwidth = 6.5,
                   pheight = 4,
                   SSplotDatMargin = 12,
                   verbose = FALSE)
  }, error = function(e) {
    warning(paste("Error generating data availability plot:", e$message))
  })
  
  # 2. Composition Plots Function
  plot_standardised_comps <- function(replist, comp_type, out_dir) {
    if (comp_type == "len") { dbase <- replist$lendbase; kind_str <- "LEN" }
    else if (comp_type == "age") { dbase <- replist$agedbase; kind_str <- "AGE" }
    else if (comp_type == "gstage") { dbase <- replist$ghostagedbase; kind_str <- "GSTAGE" }
    else return(NULL)
    
    if (is.null(dbase) || nrow(dbase) == 0) return(NULL)
    
    fleet_parts <- unique(dbase[, c("Fleet", "Part")])
    panel_width <- 3.5; panel_height <- 2.3; margin_width <- 1.2; margin_height <- 1.2
    
    for (i in 1:nrow(fleet_parts)) {
      f <- fleet_parts$Fleet[i]
      p <- fleet_parts$Part[i]
      
      fleet_data <- dbase[dbase$Fleet == f & dbase$Part == p, ]
      years <- unique(fleet_data$Yr)
      n_panels <- length(years)
      
      if (n_panels == 0) next
      
      temp_replist <- replist
      if (comp_type == "len") temp_replist$lendbase <- fleet_data
      else if (comp_type == "age") temp_replist$agedbase <- fleet_data
      else if (comp_type == "gstage") temp_replist$ghostagedbase <- fleet_data
      
      max_cols <- 2
      ncols <- min(n_panels, max_cols)
      nrows <- ceiling(n_panels / ncols)
      
      plot_width <- margin_width + (ncols * panel_width)
      plot_height <- margin_height + (nrows * panel_height)
      
      max_dim <- max(nrows, ncols)
      if (max_dim >= 3) {
        cex_reduction <- 0.66
      } else if (max_dim == 2) {
        cex_reduction <- 0.83
      } else {
        cex_reduction <- 1.0
      }
      dynamic_pointsize <- 12 / cex_reduction
      
      filename <- file.path(out_dir, paste0("comp_", comp_type, "fit_flt", f, "mkt", p, ".png"))
      png(filename, width = plot_width, height = plot_height, units = "in", res = 300, pointsize = dynamic_pointsize)
      
      tryCatch({
        r4ss::SSplotComps(temp_replist, subplots = c(1), kind = kind_str, fleets = f,
                          maxrows = nrows, maxcols = ncols,
                          mainTitle = FALSE, print = FALSE)
      }, finally = { dev.off() })
    }
  }
  
  # 3. Pearson Residuals Function
  plot_standardised_resids <- function(replist, comp_type, out_dir) {
    if (comp_type == "len") { dbase <- replist$lendbase; kind_str <- "LEN" }
    else if (comp_type == "age") { dbase <- replist$agedbase; kind_str <- "AGE" }
    else if (comp_type == "cond") { dbase <- replist$condbase; kind_str <- "cond" }
    else if (comp_type == "gstage") { dbase <- replist$ghostagedbase; kind_str <- "GSTAGE" }
    else return(NULL)
    
    if (is.null(dbase) || nrow(dbase) == 0) return(NULL)
    
    fleet_parts <- unique(dbase[, c("Fleet", "Part")])
    panel_width <- 3.0; panel_height <- 2.8; margin_width <- 1.5; margin_height <- 1.5
    
    for (i in 1:nrow(fleet_parts)) {
      f <- fleet_parts$Fleet[i]
      p <- fleet_parts$Part[i]
      
      fleet_data <- dbase[dbase$Fleet == f & dbase$Part == p, ]
      if (nrow(fleet_data) == 0) next
      
      if (comp_type == "cond") {
        group_cols <- intersect(names(fleet_data), c("Yr", "Seas", "Sex", "Gender", "gender", "sex"))
      } else {
        group_cols <- intersect(names(fleet_data), c("Yr", "Seas"))
      }
      
      n_panels <- nrow(unique(fleet_data[, group_cols, drop = FALSE]))
      if (n_panels == 0) next
      
      temp_replist <- replist
      if (comp_type == "len") temp_replist$lendbase <- fleet_data
      else if (comp_type == "age") temp_replist$agedbase <- fleet_data
      else if (comp_type == "cond") temp_replist$condbase <- fleet_data
      else if (comp_type == "gstage") temp_replist$ghostagedbase <- fleet_data
      
      max_cols <- 3
      ncols <- min(n_panels, max_cols)
      nrows <- ceiling(n_panels / ncols)
      
      plot_width <- margin_width + (ncols * panel_width)
      plot_height <- margin_height + (nrows * panel_height)
      
      max_dim <- max(nrows, ncols)
      if (max_dim >= 3) {
        cex_reduction <- 0.66
      } else if (max_dim == 2) {
        cex_reduction <- 0.83
      } else {
        cex_reduction <- 1.0
      }
      dynamic_pointsize <- 12 / cex_reduction
      
      filename <- file.path(out_dir, paste0("resid_", comp_type, "_flt", f, "mkt", p, ".png"))
      png(filename, width = plot_width, height = plot_height, units = "in", res = 300, pointsize = dynamic_pointsize)
      
      tryCatch({
        par(mar = c(2.0, 2.5, 1.5, 1.0) + 0.1, oma = c(2.0, 2.0, 1.0, 1.0),
            cex = 1.0, cex.axis = 0.9, cex.lab = 1.1)
        
        r4ss::SSplotComps(temp_replist, subplots = c(3), kind = kind_str, fleets = f,
                          maxrows = nrows, maxcols = ncols,
                          maxrows2 = nrows, maxcols2 = ncols,
                          mainTitle = FALSE, print = FALSE)
      }, finally = { dev.off() })
    }
  }
  
  # # 4. Conditional Age-at-Length with Growth Overlay Function
  plot_caal_growth_overlay <- function(replist, out_dir) {
    # Clean namespace checking
    if (!requireNamespace("ggplot2", quietly = TRUE) || !requireNamespace("dplyr", quietly = TRUE) || !requireNamespace("tidyr", quietly = TRUE)) {
      warning("Missing required packages for CAAL overlay plot.")
      return(NULL)
    }
    
    condbase <- replist$condbase
    growth_series <- replist$growthseries
    
    if (is.null(condbase) || nrow(condbase) == 0 || is.null(growth_series) || nrow(growth_series) == 0) {
      return(NULL)
    }
    
    age_col_cond <- if ("Bin" %in% names(condbase)) "Bin" else if ("Age" %in% names(condbase)) "Age" else "Bin"
    len_col_cond <- if ("Lbin_lo" %in% names(condbase)) "Lbin_lo" else if ("Lbin_mid" %in% names(condbase)) "Lbin_mid" else "Lbin_lo"
    
    # 1. Clean Observation Data
    caal_obs <- condbase[!is.na(condbase$Obs) & condbase$Obs > 0.002, ]
    n_col <- if("Nsamp_adj" %in% names(caal_obs)) "Nsamp_adj" else if("N" %in% names(caal_obs)) "N" else NULL
    if(!is.null(n_col)) {
      caal_obs <- caal_obs[!is.na(caal_obs[[n_col]]) & caal_obs[[n_col]] > 0, ]
    }
    if (nrow(caal_obs) == 0) return(NULL)
    
    # 2. Assign Base Sex
    sex_col_cond <- if ("Gender" %in% names(caal_obs)) "Gender" else if ("Sex" %in% names(caal_obs)) "Sex" else "Sex"
    caal_obs$BaseGender <- as.character(caal_obs[[sex_col_cond]])
    
    caal_obs$PlotGender <- "Unsexed"
    caal_obs$PlotGender[caal_obs$BaseGender %in% c("1", "F", "Female", "female")] <- "Female"
    caal_obs$PlotGender[caal_obs$BaseGender %in% c("2", "M", "Male", "male")] <- "Male"
    
    if ("Pick_gender" %in% names(caal_obs)) {
      pg <- as.character(caal_obs$Pick_gender)
      caal_obs$PlotGender[pg %in% c("0", "3")] <- "Unsexed"
    }
    caal_obs$PlotGender <- factor(caal_obs$PlotGender, levels = c("Female", "Male", "Unsexed"))
    
    # 3. Sum Proportions for Clean Plotting
    caal_obs <- caal_obs %>%
      dplyr::group_by(Yr, Fleet, PlotGender, .data[[age_col_cond]], .data[[len_col_cond]]) %>%
      dplyr::summarise(Obs = sum(Obs, na.rm = TRUE), .groups = "drop")
    
    # 4. Format Time-Varying Growth Series with Type-Safe Fallback Year Mapping
    valid_growth_years <- unique(growth_series$Yr)
    obs_years <- unique(caal_obs$Yr)
    
    mapped_years <- data.frame(
      ObsYr = obs_years,
      GrowthYr = vapply(obs_years, function(y) {
        if (y %in% valid_growth_years) return(as.numeric(y))
        as.numeric(valid_growth_years[which.min(abs(valid_growth_years - y))])
      }, numeric(1))
    )
    
    # 5. Robust Regex Pivoting (Eliminates brittle id_cols dependency)
    growth_long <- growth_series %>%
      dplyr::filter(Seas == 1) %>%
      dplyr::inner_join(mapped_years, by = c("Yr" = "GrowthYr"), relationship = "many-to-many") %>%
      dplyr::mutate(Yr = ObsYr) %>% 
      dplyr::select(-ObsYr) %>%
      tidyr::pivot_longer(
        cols = tidyr::matches("^\\d+$"), # Strictly targets only numeric age columns
        names_to = "Age",
        values_to = "Len_Mid",
        names_transform = list(Age = as.numeric)
      ) %>%
      dplyr::filter(!is.na(Age))
    
    # 6. Extract Sex/Morph for Growth Lines
    sex_col_gro <- if ("Sex" %in% names(growth_long)) "Sex" else 
      if ("Gender" %in% names(growth_long)) "Gender" else 
        if ("Morph" %in% names(growth_long)) "Morph" else NULL
    
    growth_long$PlotGender <- "Unsexed"
    if (!is.null(sex_col_gro)) {
      gro_sex <- as.character(growth_long[[sex_col_gro]])
      growth_long$PlotGender[gro_sex %in% c("1", "F", "Female", "female")] <- "Female"
      growth_long$PlotGender[gro_sex %in% c("2", "M", "Male", "male")] <- "Male"
    }
    growth_long$PlotGender <- factor(growth_long$PlotGender, levels = c("Female", "Male", "Unsexed"))
    
    pattern_col_gro <- if ("Pattern" %in% names(growth_long)) "Pattern" else if ("Morph" %in% names(growth_long)) "Morph" else NULL
    if (!is.null(pattern_col_gro)) {
      growth_long$GrowthPattern <- as.factor(growth_long[[pattern_col_gro]])
    } else {
      growth_long$GrowthPattern <- as.factor("1")
    }
    
    # 7. Execute Faceted Plotting
    sex_colors <- c("Female" = "#F8766D", "Male" = "#00BFC4", "Unsexed" = "#999999")
    fleets <- unique(caal_obs$Fleet)
    
    for (f in fleets) {
      fleet_data <- caal_obs[caal_obs$Fleet == f, ]
      if (nrow(fleet_data) == 0) next
      
      years <- sort(unique(fleet_data$Yr))
      n_years <- length(years)
      if (n_years == 0) next
      
      fleet_data$Yr <- factor(fleet_data$Yr, levels = years)
      fleet_growth <- growth_long[growth_long$Yr %in% years, ]
      fleet_growth$Yr <- factor(fleet_growth$Yr, levels = years)
      
      ncols <- min(n_years, 3)
      nrows <- ceiling(n_years / ncols)
      plot_width <- max(6, 1.5 + (ncols * 3.0))
      plot_height <- max(4, 1.5 + (nrows * 2.8))
      
      plt <- ggplot2::ggplot() +
        ggplot2::geom_point(data = fleet_data, ggplot2::aes(x = .data[[age_col_cond]], y = .data[[len_col_cond]], colour = PlotGender), size = 2, alpha = 0.8, stroke = 0) +
        ggplot2::geom_line(data = fleet_growth, ggplot2::aes(x = Age, y = Len_Mid, colour = PlotGender, group = interaction(PlotGender, GrowthPattern)),
                           linetype = "solid", linewidth = 1.2) +
        ggplot2::facet_wrap(~ Yr, ncol = ncols, drop = FALSE) +
        ggplot2::scale_colour_manual(values = sex_colors, drop = FALSE) +
        ggplot2::guides(
          colour = ggplot2::guide_legend(override.aes = list(size = 5, alpha = 1)),
          linetype = ggplot2::guide_legend(title = "Growth Pattern")
        ) +
        ggplot2::labs(
          title = paste0("Fleet ", f, " Conditional Age-at-Length Overlay"),
          x = "Age (years)",
          y = "Length (mm)",
          colour = "Sex"
        ) +
        ggplot2::theme_bw(base_family = "Arial") +
        ggplot2::theme(
          legend.position = "bottom",
          plot.title = ggplot2::element_text(face = "bold", hjust = 0.5),
          strip.text = ggplot2::element_text(face = "bold"),
          panel.grid.minor = ggplot2::element_blank()
        )
      
      filename <- file.path(out_dir, paste0("caal_growth_overlay_flt", f, "_combined.png"))
      ggplot2::ggsave(filename, plot = plt, width = plot_width, height = plot_height, dpi = 300, bg = "white")
    }
  }
  
  # 5. Raw Data Composition Bar Charts (from .dat file)
  plot_raw_comp_barcharts <- function(replist, output_dir, out_dir) {
    if (!requireNamespace("ggplot2", quietly = TRUE) ||
        !requireNamespace("dplyr", quietly = TRUE) ||
        !requireNamespace("tidyr", quietly = TRUE)) {
      warning("Missing required packages for raw composition bar charts.")
      return(NULL)
    }
    
    # Locate the .dat file inside output_dir
    dat_name <- if (!is.null(replist$Data_File) && nzchar(replist$Data_File)) basename(replist$Data_File) else "datafile.dat"
    dat_file_path <- file.path(output_dir, dat_name)
    if (!file.exists(dat_file_path)) {
      dat_file_path <- file.path(output_dir, "datafile.dat")
    }
    if (!file.exists(dat_file_path)) {
      warning(paste("Raw bar charts skipped: .dat file not found in", output_dir))
      return(NULL)
    }
    
    dat_obj <- r4ss::SS_readdat(file = dat_file_path, verbose = FALSE)
    
    standardise_names <- function(df) {
      if (is.null(df) || nrow(df) == 0) return(df)
      lower_names <- tolower(names(df))
      if ("year" %in% lower_names) names(df)[lower_names == "year"] <- "Yr"
      if ("fltsvy" %in% lower_names) names(df)[lower_names == "fltsvy"] <- "Fleet"
      if ("fleet" %in% lower_names) names(df)[lower_names == "fleet"] <- "Fleet"
      if ("gender" %in% lower_names) names(df)[lower_names == "gender"] <- "Gender"
      if ("sex" %in% lower_names) names(df)[lower_names == "sex"] <- "Gender"
      if ("nsamp" %in% lower_names) names(df)[lower_names == "nsamp"] <- "Nsamp"
      if ("part" %in% lower_names) names(df)[lower_names == "part"] <- "Part"
      return(df)
    }
    
    run_bar_type <- function(comp_type) {
      if (comp_type == "length") {
        comp_data <- standardise_names(dat_obj$lencomp)
        if (is.null(comp_data) || nrow(comp_data) == 0) return(NULL)
        bin_cols <- grep("^[fm][0-9]+", names(comp_data), value = TRUE)
        raw_long <- comp_data %>%
          dplyr::filter(Yr > 0) %>%
          dplyr::select(Yr, Fleet, Gender, Part, Nsamp, dplyr::all_of(bin_cols)) %>%
          tidyr::pivot_longer(cols = dplyr::all_of(bin_cols), names_to = "Bin_Raw", values_to = "Proportion") %>%
          dplyr::mutate(
            Sex_Label = dplyr::case_when(
              Gender == 3 & grepl("^f", Bin_Raw) ~ "Female",
              Gender == 3 & grepl("^m", Bin_Raw) ~ "Male",
              TRUE ~ "Combined"
            ),
            Bin = as.numeric(gsub("^[fm]", "", Bin_Raw)),
            Fish_Count = Proportion
          )
        x_label <- "Length (cm)"
        file_prefix <- "Length_Comp_Raw_Bar_Chart_Fleet_"
        csv_name <- "Length_Raw_Means_Summary.csv"
      } else {
        comp_data <- standardise_names(dat_obj$agecomp)
        if (is.null(comp_data) || nrow(comp_data) == 0) return(NULL)
        if ("lbin_lo" %in% tolower(names(comp_data))) {
          names(comp_data)[tolower(names(comp_data)) == "lbin_lo"] <- "Lbin_lo"
        }
        bin_cols <- grep("^[fm][0-9]+", names(comp_data), value = TRUE)
        raw_long <- comp_data %>%
          dplyr::filter(Yr > 0, Lbin_lo < 0) %>%
          dplyr::select(Yr, Fleet, Gender, Part, Nsamp, dplyr::all_of(bin_cols)) %>%
          tidyr::pivot_longer(cols = dplyr::all_of(bin_cols), names_to = "Bin_Raw", values_to = "Proportion") %>%
          dplyr::mutate(
            Sex_Label = dplyr::case_when(
              Gender == 3 & grepl("^f", Bin_Raw) ~ "Female",
              Gender == 3 & grepl("^m", Bin_Raw) ~ "Male",
              TRUE ~ "Combined"
            ),
            Bin = as.numeric(gsub("^[fm]", "", Bin_Raw)),
            Fish_Count = Proportion
          )
        x_label <- "Age (years)"
        file_prefix <- "Age_Comp_Raw_Bar_Chart_Fleet_"
        csv_name <- "Age_Raw_Means_Summary.csv"
      }
      
      if (nrow(raw_long) == 0) return(NULL)
      
      max_bin <- max(raw_long$Bin[raw_long$Fish_Count > 0], na.rm = TRUE)
      if (!is.finite(max_bin)) return(NULL)
      x_step <- if (comp_type == "length") 10 else 2
      x_upper <- ceiling(max_bin / x_step) * x_step
      x_breaks <- seq(0, x_upper, by = x_step)
      x_limits <- c(0, x_upper)
      
      fleets <- unique(raw_long$Fleet)
      mean_list <- list()
      
      for (f in fleets) {
        fleet_summary <- raw_long %>%
          dplyr::filter(Fleet == f) %>%
          dplyr::mutate(Sex_Label = factor(Sex_Label, levels = c("Combined", "Female", "Male"))) %>%
          dplyr::group_by(Yr, Bin, Sex_Label) %>%
          dplyr::summarise(True_Count = sum(Fish_Count, na.rm = TRUE), .groups = "drop") %>%
          dplyr::filter(True_Count > 0)
        
        if (nrow(fleet_summary) == 0) next
        
        fleet_totals <- fleet_summary %>%
          dplyr::group_by(Yr) %>%
          dplyr::summarise(
            Total_Fish = sum(True_Count),
            Mean_Value = sum(Bin * True_Count) / sum(True_Count),
            .groups = "drop"
          ) %>%
          dplyr::mutate(Fleet = f, Comp_Type = comp_type)
        
        mean_list[[as.character(f)]] <- fleet_totals
        
        anno_data <- fleet_totals %>%
          dplyr::mutate(
            year_label = as.character(Yr),
            n_label = paste0("n = ", format(round(Total_Fish), big.mark = ","))
          )
        
        p <- ggplot2::ggplot(fleet_summary, ggplot2::aes(x = Bin, y = True_Count, fill = Sex_Label)) +
          ggplot2::geom_col(position = "stack", colour = "black", width = 1, linewidth = 0.4) +
          ggplot2::facet_wrap(~ Yr, ncol = 2, scales = "free_y") +
          ggplot2::geom_text(data = anno_data, ggplot2::aes(x = Inf, y = Inf, label = year_label),
                             hjust = 1.3, vjust = 1.6, size = 4.2, inherit.aes = FALSE) +
          ggplot2::geom_text(data = anno_data, ggplot2::aes(x = Inf, y = Inf, label = n_label),
                             hjust = 1.3, vjust = 3.4, size = 3.8, fontface = "italic", inherit.aes = FALSE) +
          ggplot2::labs(x = x_label, y = "Fish Count (Raw Sum)") +
          ggplot2::scale_x_continuous(breaks = x_breaks, expand = c(0, 0)) +
          ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.25))) +
          ggplot2::coord_cartesian(xlim = x_limits) +
          ggplot2::scale_fill_manual(
            values = c("Combined" = "grey70", "Female" = "#E41A1C", "Male" = "#377EB8"),
            drop = TRUE
          ) +
          ggplot2::theme_minimal() +
          ggplot2::theme(
            text = ggplot2::element_text(colour = "black", family = "sans"),
            axis.title.x = ggplot2::element_text(size = 12, margin = ggplot2::margin(t = 10)),
            axis.title.y = ggplot2::element_text(size = 12, margin = ggplot2::margin(r = 10)),
            axis.text = ggplot2::element_text(size = 10, colour = "black"),
            legend.position = "bottom",
            legend.title = ggplot2::element_blank(),
            strip.background = ggplot2::element_blank(),
            strip.text = ggplot2::element_blank(),
            panel.grid.major = ggplot2::element_blank(),
            panel.grid.minor = ggplot2::element_blank(),
            aspect.ratio = 3 / 4,
            panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.6),
            axis.line = ggplot2::element_blank(),
            axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.5),
            axis.ticks.length = grid::unit(0.12, "cm"),
            panel.spacing.x = grid::unit(2, "lines"),
            panel.spacing.y = grid::unit(1.5, "lines"),
            plot.margin = ggplot2::margin(15, 15, 15, 15)
          )
        
        if (length(unique(fleet_summary$Sex_Label)) == 1 && unique(fleet_summary$Sex_Label) == "Combined") {
          p <- p + ggplot2::theme(legend.position = "none")
        }
        
        n_years <- length(unique(fleet_summary$Yr))
        n_rows <- ceiling(n_years / 2)
        plot_height <- max(4.5, 2.0 + (n_rows * 2.8))
        
        file_path <- file.path(out_dir, paste0(file_prefix, f, ".png"))
        ggplot2::ggsave(file_path, plot = p, width = 7.5, height = plot_height, dpi = 300, bg = "white", limitsize = FALSE)
      }
      
      if (length(mean_list) > 0) {
        write.csv(dplyr::bind_rows(mean_list), file.path(out_dir, csv_name), row.names = FALSE)
      }
    }
    
    run_bar_type("length")
    run_bar_type("age")
  }
  
  # Refactored execution commands using standard warning streams instead of print
  tryCatch(plot_standardised_comps(replist, "len", custom_dir), error=function(e) warning(paste("Len Comp Error:", e$message)))
  tryCatch(plot_standardised_comps(replist, "age", custom_dir), error=function(e) warning(paste("Age Comp Error:", e$message)))
  tryCatch(plot_standardised_comps(replist, "gstage", custom_dir), error=function(e) warning(paste("Ghost Age Error:", e$message)))
  tryCatch(plot_standardised_resids(replist, "cond", custom_dir), error=function(e) warning(paste("Resid Error:", e$message)))
  tryCatch(plot_caal_growth_overlay(replist, custom_dir), error=function(e) warning(paste("CAAL Overlay Error:", e$message)))
  tryCatch(plot_raw_comp_barcharts(replist, output_dir, custom_dir), error = function(e) warning(paste("Raw Bar Chart Error:", e$message)))
  
}

generate_single_REP_plots <- function(replist, output_dir, model_name) {
  
  # Source the script locally so parallel workers can access it
  # source("SSplotComparisonsREP.R", local = TRUE)
  
  # Place the replist in a named list
  models_list <- list(replist)
  names(models_list) <- model_name
  
  # Summarise the single-model list
  mod.sum <- r4ss::SSsummarize(models_list)
  
  # Safely extract Natural Mortality matching the DPIRD plots logic
  NatM <- NA
  m_match <- grep("NatM", replist$parameters$Label)
  if (length(m_match) > 0) {
    NatM <- replist$parameters$Value[m_match[1]]
  } else {
    warning("Could not find Natural Mortality parameter; defaulting to 0.1 for REP plots.")
    NatM <- 0.1 
  }
  
  # Calculate reference points
  Ftarg_val <- (2/3) * NatM
  Fthresh_val <- NatM
  Flim_val <- (3/2) * NatM
  
  # Define your target directory
  target_plotdir <- file.path(output_dir, "REP")
  if (!dir.exists(target_plotdir)) {
    dir.create(target_plotdir, recursive = TRUE)
  }
  
  # Run the plotting function with explicitly defined r4ss defaults
  SSplotComparisons_REP(
    summaryoutput = mod.sum,
    endyrvec = replist$endyr,
    plot = FALSE,
    print = TRUE,                  
    plotdir = target_plotdir,
    btarg = 0.4,
    minbthresh = 0.2,
    filenameprefix = "",
    legend = TRUE,
    Ftarg = Ftarg_val,
    Fthresh = Fthresh_val,
    Flim = Flim_val,
    legendlabels = c(model_name),
    png = TRUE,
    pwidth = 6.5,          # Matches standard SS_plots width
    pheight = 4,         # Matches standard SS_plots height
    punits = "in",       # Standard units
    res = 300,           # Standard resolution
    ptsize = 10          # Matches standard SS_plots font scaling
  )
}