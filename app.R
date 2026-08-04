library(shiny)
library(agricolae)
library(readxl)
library(openxlsx)
library(ggplot2)
library(officer)
library(rvg)

# Custom High-Contrast Publication Palette
bold_palette <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999")

# ==============================================================================
# ROBUST COLUMN STANDARDISATION UTILITY (Flexible column detection)
# ==============================================================================
standardize_names <- function(df) {
  names(df) <- tolower(trimws(names(df)))
  
  # Standardize Replication column
  rep_idx <- which(names(df) %in% c("rep", "replication"))
  if (length(rep_idx) > 0) {
    names(df)[rep_idx[1]] <- "rep"
  }
  
  # Standardize Genotype/Treatment column
  treat_idx <- which(names(df) %in% c("treatment", "treatments", "genotype", "genotypes", "varieties", "variety", "trt", "line", "lines", "strain", "cultivar", "hybrid"))
  if (length(treat_idx) > 0) {
    names(df)[treat_idx[1]] <- "genotype"
  } else {
    # Fallback to first column that isn't rep or block
    exclude_cols <- c("rep", "block", "sl. no.", "s.n.", "id", "sl.no", "serial")
    valid_cols <- setdiff(names(df), exclude_cols)
    if (length(valid_cols) > 0) {
      names(df)[which(names(df) == valid_cols[1])] <- "genotype"
    } else if (ncol(df) > 0) {
      names(df)[1] <- "genotype"
    }
  }
  
  return(df)
}

# 2-Factor Column Standardisation (Strictly Positional)
standardize_2factor_names <- function(df) {
  names(df) <- tolower(trimws(names(df)))
  
  # Position-based standardization
  if (ncol(df) >= 3) {
    names(df)[1] <- "rep"
    names(df)[2] <- "factor_a"
    names(df)[3] <- "factor_b"
  }
  
  return(df)
}

# ==============================================================================
# ROBUST GENOTYPE SORTING UTILITY (Supports numeric and alphabetic genotypes)
# ==============================================================================
sort_genotypes <- function(x) {
  x_char <- as.character(unique(x))
  num_conversion <- suppressWarnings(as.numeric(x_char))
  if (all(!is.na(num_conversion))) {
    return(x_char[order(num_conversion)])
  } else {
    return(sort(x_char))
  }
}

# ==============================================================================
# UNIFIED FILE-READING UTILITY (Supports csv, xls, xlsx, xlsm)
# ==============================================================================
read_any_file <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext == "csv") {
    return(as.data.frame(read.csv(file_path, check.names = FALSE)))
  } else {
    return(as.data.frame(read_excel(file_path)))
  }
}

# ==============================================================================
# STATISTICAL FORMATTING & ROW-COMPILER UTILITIES
# ==============================================================================

# Construct Formatted 1-Factor / Alpha Lattice Rows
construct_1factor_rows <- function(r1, r2 = NULL, single_year = TRUE, var_name, design, genotypes) {
  if (design == "alpha_adj" || design == "alpha_unadj") {
    row_labels <- c(
      as.character(genotypes),
      "-------------------------", 
      "min",
      "max",
      "Mean",
      "-------------------------", 
      "F Test",
      "SEm(±)",
      "LSD(0.05)",
      "CV, %",
      "-------------------------"  
    )
    
    min_val <- min(r1$means, na.rm = TRUE)
    max_val <- max(r1$means, na.rm = TRUE)
    
    col_y1 <- c(
      paste0(format(round(r1$means, 2), nsmall=2), r1$letters),
      "-------------------------",
      format(round(min_val, 2), nsmall=2),
      format(round(max_val, 2), nsmall=2),
      format(round(r1$gm, 2), nsmall=2),
      "-------------------------",
      r1$p_text,
      format(round(r1$sem, 3), nsmall=3),
      format(round(r1$lsd, 3), nsmall=3),
      format(round(r1$cv, 2), nsmall=2),
      "-------------------------"
    )
    
    if (single_year) {
      res_df <- data.frame(Genotype = row_labels, Value = col_y1, stringsAsFactors = FALSE)
      names(res_df)[2] <- toupper(var_name)
      return(res_df)
    } else {
      min_val2 <- min(r2$means, na.rm = TRUE)
      max_val2 <- max(r2$means, na.rm = TRUE)
      
      col_y2 <- c(
        paste0(format(round(r2$means, 2), nsmall=2), r2$letters),
        "-------------------------",
        format(round(min_val2, 2), nsmall=2),
        format(round(max_val2, 2), nsmall=2),
        format(round(r2$gm, 2), nsmall=2),
        "-------------------------",
        r2$p_text,
        format(round(r2$sem, 3), nsmall=3),
        format(round(r2$lsd, 3), nsmall=3),
        format(round(r2$cv, 2), nsmall=2),
        "-------------------------"
      )
      
      pooled_means <- (r1$means + r2$means) / 2
      pooled_gm <- (r1$gm + r2$gm) / 2
      pooled_cv <- (r1$cv + r2$cv) / 2
      
      col_pooled <- c(
        format(round(pooled_means, 2), nsmall=2),
        "-------------------------",
        format(round(min(pooled_means), 2), nsmall=2),
        format(round(max(pooled_means), 2), nsmall=2),
        format(round(pooled_gm, 2), nsmall=2),
        "-------------------------",
        "",
        "",
        "",
        format(round(pooled_cv, 2), nsmall=2),
        "-------------------------"
      )
      
      res_df <- data.frame(
        Genotype = row_labels,
        Y1 = col_y1,
        Y2 = col_y2,
        Pooled = col_pooled,
        stringsAsFactors = FALSE
      )
      return(res_df)
    }
  } else {
    row_labels <- c(
      as.character(genotypes),
      "F Test",
      "SEm(±)",
      "LSD(0.05)",
      "CV, %",
      "Grand Mean"
    )
    
    col_y1 <- c(
      paste0(format(round(r1$means, 2), nsmall=2), r1$letters),
      r1$p_text,
      format(round(r1$sem, 3), nsmall=3),
      format(round(r1$lsd, 3), nsmall=3),
      format(round(r1$cv, 2), nsmall=2),
      format(round(r1$gm, 2), nsmall=2)
    )
    
    if (single_year) {
      res_df <- data.frame(Genotype = row_labels, Value = col_y1, stringsAsFactors = FALSE)
      names(res_df)[2] <- toupper(var_name)
      return(res_df)
    } else {
      col_y2 <- c(
        paste0(format(round(r2$means, 2), nsmall=2), r2$letters),
        r2$p_text,
        format(round(r2$sem, 3), nsmall=3),
        format(round(r2$lsd, 3), nsmall=3),
        format(round(r2$cv, 2), nsmall=2),
        format(round(r2$gm, 2), nsmall=2)
      )
      
      pooled_means <- (r1$means + r2$means) / 2
      pooled_gm <- (r1$gm + r2$gm) / 2
      pooled_cv <- (r1$cv + r2$cv) / 2
      
      col_pooled <- c(
        format(round(pooled_means, 2), nsmall=2),
        "",
        "",
        "",
        format(round(pooled_cv, 2), nsmall=2),
        format(round(pooled_gm, 2), nsmall=2)
      )
      
      res_df <- data.frame(
        Genotype = row_labels,
        Y1 = col_y1,
        Y2 = col_y2,
        Pooled = col_pooled,
        stringsAsFactors = FALSE
      )
      return(res_df)
    }
  }
}

# Construct Formatted 2-Factor Continuous Table Rows
construct_2factor_rows <- function(r1, r2 = NULL, single_year = TRUE, var_name, factor_a_col_name, factor_b_col_name, design) {
  # Format factor labels as Factor A: (Factor Name)
  fact_a_name <- paste0("Factor A: ", factor_a_col_name)
  fact_b_name <- paste0("Factor B: ", factor_b_col_name)
  fact_ab_name <- "Factor A * Factor B"
  
  levels_a <- r1$levels_a
  levels_b <- r1$levels_b
  comb_names <- r1$comb_names
  
  row_labels <- c(
    fact_a_name,
    paste0(levels_a),
    "F Test",
    "SEm(±)",
    "LSD(0.05)",
    fact_b_name,
    paste0(levels_b),
    "F Test",
    "SEm(±)",
    "LSD(0.05)",
    "CV, %",
    "Factor A * Factor B (F test)",
    "Grand Mean",
    "Interaction",
    fact_ab_name,
    comb_names,
    "F Test",
    "SEm(±)",
    "LSD(0.05)",
    "CV, %",
    "Grand Mean"
  )
  
  col_y1 <- c(
    "", 
    r1$vals_a,
    r1$sig_a,
    format(round(r1$sem_a, 3), nsmall=3),
    format(round(r1$lsd_val_a, 3), nsmall=3),
    "", 
    r1$vals_b,
    r1$sig_b,
    format(round(r1$sem_b, 3), nsmall=3),
    format(round(r1$lsd_val_b, 3), nsmall=3),
    format(round(r1$cv_val, 2), nsmall=2),
    r1$sig_ab,
    format(round(r1$gm, 3), nsmall=3),
    "", 
    "", 
    r1$vals_ab,
    r1$sig_ab,
    format(round(r1$sem_ab, 3), nsmall=3),
    format(round(r1$lsd_val_ab, 3), nsmall=3),
    format(round(r1$cv_val_ab, 2), nsmall=2),
    format(round(r1$gm, 3), nsmall=3)
  )
  
  if (single_year) {
    res_df <- data.frame(Treatments = row_labels, Value = col_y1, stringsAsFactors = FALSE)
    names(res_df)[2] <- toupper(var_name)
    return(res_df)
  } else {
    col_y2 <- c(
      "",
      r2$vals_a,
      r2$sig_a,
      format(round(r2$sem_a, 3), nsmall=3),
      format(round(r2$lsd_val_a, 3), nsmall=3),
      "",
      r2$vals_b,
      r2$sig_b,
      format(round(r2$sem_b, 3), nsmall=3),
      format(round(r2$lsd_val_b, 3), nsmall=3),
      format(round(r2$cv_val, 2), nsmall=2),
      r2$sig_ab,
      format(round(r2$gm, 3), nsmall=3),
      "",
      "",
      r2$vals_ab,
      r2$sig_ab,
      format(round(r2$sem_ab, 3), nsmall=3),
      format(round(r2$lsd_val_ab, 3), nsmall=3),
      format(round(r2$cv_val_ab, 2), nsmall=2),
      format(round(r2$gm, 3), nsmall=3)  # Corrected line
    )
    
    pooled_a <- format(round((r1$means_a + r2$means_a) / 2, 3), nsmall = 3)
    pooled_b <- format(round((r1$means_b + r2$means_b) / 2, 3), nsmall = 3)
    pooled_ab <- format(round((r1$means_ab + r2$means_ab) / 2, 3), nsmall = 3)
    pooled_gm <- format(round((r1$gm + r2$gm) / 2, 3), nsmall = 3)
    pooled_cv <- format(round((r1$cv_val + r2$cv_val) / 2, 2), nsmall = 2)
    pooled_cv_ab <- format(round((r1$cv_val_ab + r2$cv_val_ab) / 2, 2), nsmall = 2)
    
    col_pooled <- c(
      "",
      pooled_a,
      "", 
      "", 
      "", 
      "",
      pooled_b,
      "",
      "",
      "",
      pooled_cv,
      "", 
      pooled_gm,
      "",
      "",
      pooled_ab,
      "",
      "",
      "",
      pooled_cv_ab,
      pooled_gm
    )
    
    res_df <- data.frame(
      Treatments = row_labels,
      Y1 = col_y1,
      Y2 = col_y2,
      Pooled = col_pooled,
      stringsAsFactors = FALSE
    )
    return(res_df)
  }
}

# ==============================================================================
# BIVARIATE REGRESSION STATISTICS CALCULATOR
# ==============================================================================
compute_regression_stats <- function(df, x_var, y_col) {
  df <- as.data.frame(df)
  x_vals <- as.numeric(as.character(df[[x_var]]))
  y_vals <- as.numeric(as.character(df[[y_col]]))
  
  complete_idx <- complete.cases(x_vals, y_vals)
  x_vals <- x_vals[complete_idx]
  y_vals <- y_vals[complete_idx]
  
  if (length(x_vals) < 2 || sd(x_vals) == 0 || sd(y_vals) == 0) {
    return(list(
      stats_text = "Equation: N/A\nR: N/A\nR2: N/A\nRMSE: N/A",
      slope = NA, intercept = NA, r = NA, r2 = NA, rmse = NA
    ))
  }
  
  model <- lm(y_vals ~ x_vals)
  coefs <- coef(model)
  
  slope <- coefs[2]
  intercept <- coefs[1]
  
  r_val <- cor(x_vals, y_vals)
  r2_val <- summary(model)$r.squared
  rmse_val <- sqrt(mean(residuals(model)^2))
  
  equation <- paste0("Y = ", format(round(slope, 3), nsmall = 3), "X ", 
                     if (intercept >= 0) "+ " else "- ", 
                     format(round(abs(intercept), 3), nsmall = 3))
  
  stats_text <- paste0(
    "Equation: ", equation, "\n",
    "R: ", format(round(r_val, 3), nsmall = 3), "\n",
    "R2: ", format(round(r2_val, 3), nsmall = 3), "\n",
    "RMSE: ", format(round(rmse_val, 3), nsmall = 3)
  )
  return(list(
    stats_text = stats_text, slope = slope, intercept = intercept, r = r_val, r2 = r2_val, rmse = rmse_val
  ))
}

plot_bivariate_relationship <- function(df, x_var, y_var) {
  df <- as.data.frame(df)
  df[[x_var]] <- as.numeric(as.character(df[[x_var]]))
  df[[y_var]] <- as.numeric(as.character(df[[y_var]]))
  
  stats <- compute_regression_stats(df, x_var, y_var)
  
  x_min <- min(df[[x_var]], na.rm = TRUE)
  x_max <- max(df[[x_var]], na.rm = TRUE)
  y_min <- min(df[[y_var]], na.rm = TRUE)
  y_max <- max(df[[y_var]], na.rm = TRUE)
  
  text_x <- x_max - 0.02 * (x_max - x_min)
  text_y <- y_min + 0.02 * (y_max - y_min)
  
  p <- ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]])) +
    geom_point(color = "red", size = 3) +
    geom_smooth(method = "lm", color = "blue", fill = "lightblue", alpha = 0.2, size = 1) +
    annotate("label", x = text_x, y = text_y, label = stats$stats_text, 
             hjust = 1, vjust = 0, size = 4.5, fontface = "bold",
             color = "black", fill = "white", label.size = 0.5) +
    labs(
      title = paste0("Relationship between ", toupper(x_var), " and ", toupper(y_var)),
      x = toupper(x_var),
      y = toupper(y_var)
    ) +
    theme_bw(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black", face = "bold"),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_line(color = "gray95")
    )
  return(p)
}

# ==============================================================================
# STATISTICAL ENGINE FUNCTIONS
# ==============================================================================

get_signif_code <- function(p) {
  if (is.na(p)) return("ns")
  if (p < 0.001) return("***")
  if (p < 0.01) return("**")
  else if (p < 0.05) return("*")
  else return("ns")
}

# 1-Factor ANOVA & DMRT Engine
get_results_1factor <- function(dat, var, design = "rcbd") {
  dat <- as.data.frame(dat)
  dat <- standardize_names(dat)
  
  dat[[var]] <- as.numeric(as.character(dat[[var]]))
  sorted_genotypes <- sort_genotypes(dat$genotype)
  dat$genotype <- factor(dat$genotype, levels = sorted_genotypes)
  
  if (!"rep" %in% names(dat) || all(is.na(dat$rep))) {
    dat$rep <- ave(1:nrow(dat), dat$genotype, FUN = seq_along)
  }
  dat$rep <- as.factor(dat$rep)
  
  if (design == "crd") {
    f <- as.formula(paste0("`", var, "` ~ genotype"))
    model <- lm(f, data = dat)
    anova_tab <- anova(model)
    
    mse <- anova_tab["Residuals", "Mean Sq"]
    df_err <- anova_tab["Residuals", "Df"]
    
    complete_dat <- dat[!is.na(dat[[var]]), ]
    r <- nrow(complete_dat) / length(unique(complete_dat$genotype))
    gm <- mean(dat[[var]], na.rm = TRUE)
    
    duncan_obj <- duncan.test(model, "genotype", DFerror = df_err, MSerror = mse)
    groups <- duncan_obj$groups
    groups_sorted <- groups[match(sorted_genotypes, rownames(groups)), ]
    
    lsd_obj <- LSD.test(model, "genotype", DFerror = df_err, MSerror = mse)
    p <- anova_tab["genotype", "Pr(>F)"]
    p_str <- get_signif_code(p)
    
    return(list(
      means = unname(groups_sorted[[1]]),
      letters = unname(as.character(groups_sorted[[2]])),
      sem = unname(sqrt(mse/r)),
      p_text = p_str,
      lsd = unname(lsd_obj$statistics$LSD),
      cv = unname((sqrt(mse)/gm)*100),
      gm = unname(gm)
    ))
    
  } else if (design == "alpha_adj") {
    dat$block <- as.factor(dat$block)
    r_reps <- length(unique(dat$rep))
    tot_blocks <- length(unique(paste(dat$rep, dat$block)))
    s_blocks_per_rep <- tot_blocks / r_reps
    num_genotypes <- length(unique(dat$genotype))
    k_size <- round(num_genotypes / s_blocks_per_rep)
    
    pbib <- PBIB.test(block = dat$block, trt = dat$genotype, replication = dat$rep, 
                      y = dat[[var]], k = k_size, method = "REML", test = "lsd", console = FALSE)
    
    anova_tab <- pbib$ANOVA
    means_df <- pbib$means
    groups_df <- pbib$groups
    
    means_df_sorted <- means_df[match(sorted_genotypes, rownames(means_df)), ]
    groups_df_sorted <- groups_df[match(sorted_genotypes, rownames(groups_df)), ]
    
    mean_adj_col <- grep("adj", colnames(means_df_sorted), value = TRUE)
    mean_adj_val <- if (length(mean_adj_col) > 0) means_df_sorted[[mean_adj_col]] else means_df_sorted[[2]]
    
    letters_col <- grep("group", colnames(groups_df_sorted), value = TRUE)
    letters_val <- if (length(letters_col) > 0) as.character(groups_df_sorted[[letters_col]]) else as.character(groups_df_sorted[[2]])
    
    std_err_col <- grep("se|std|err", colnames(means_df_sorted), ignore.case = TRUE, value = TRUE)
    sem_val <- if (length(std_err_col) > 0) {
      mean(means_df_sorted[[std_err_col]], na.rm = TRUE)
    } else {
      mse_val <- if (!is.null(pbib$statistics$MSerror)) pbib$statistics$MSerror else pbib$statistics$Residual
      if (is.null(mse_val)) mse_val <- pbib$statistics[[3]]
      sqrt(mse_val / r_reps)
    }
    
    p_row <- grep("trt|genotype", rownames(anova_tab), ignore.case = TRUE)
    p <- if (length(p_row) > 0) anova_tab[p_row[1], "Pr(>F)"] else NA
    p_str <- get_signif_code(p)
    
    df_err <- pbib$statistics$Df
    lsd_val <- if (!is.null(pbib$statistics$LSD)) pbib$statistics$LSD else {
      sed_val <- mean(pbib$comparison$stderr, na.rm = TRUE)
      if (!is.na(sed_val)) sed_val * qt(0.975, df = df_err) else NA
    }
    
    return(list(
      means = unname(mean_adj_val),
      letters = unname(letters_val),
      sem = unname(sem_val),
      p_text = p_str,
      lsd = unname(lsd_val),
      cv = unname(pbib$statistics$CV),
      gm = unname(pbib$statistics$Mean)
    ))
    
  } else { 
    f <- as.formula(paste0("`", var, "` ~ rep + genotype"))
    model <- lm(f, data = dat)
    anova_tab <- anova(model)
    
    mse <- anova_tab["Residuals", "Mean Sq"]
    df_err <- anova_tab["Residuals", "Df"]
    
    complete_dat <- dat[!is.na(dat[[var]]), ]
    r <- nrow(complete_dat) / length(unique(complete_dat$genotype))
    gm <- mean(dat[[var]], na.rm = TRUE)
    
    duncan_obj <- duncan.test(model, "genotype", DFerror = df_err, MSerror = mse)
    groups <- duncan_obj$groups
    groups_sorted <- groups[match(sorted_genotypes, rownames(groups)), ]
    
    lsd_obj <- LSD.test(model, "genotype", DFerror = df_err, MSerror = mse)
    p <- anova_tab["genotype", "Pr(>F)"]
    p_str <- get_signif_code(p)
    
    return(list(
      means = unname(groups_sorted[[1]]),
      letters = unname(as.character(groups_sorted[[2]])),
      sem = unname(sqrt(mse/r)),
      p_text = p_str,
      lsd = unname(lsd_obj$statistics$LSD),
      cv = unname((sqrt(mse)/gm)*100),
      gm = unname(gm)
    ))
  }
}

# 2-Factor ANOVA Engine (CRD, RCBD, Split-Plot, Strip-Plot)
get_results_2factor_updated <- function(d, var, design = "rcbd_2f", main_is_col2 = TRUE) {
  d <- as.data.frame(d)
  d <- standardize_2factor_names(d)
  d[[var]] <- as.numeric(as.character(d[[var]]))
  
  if (!"rep" %in% names(d) || all(is.na(d$rep))) {
    d$rep <- ave(1:nrow(d), d$factor_a, d$factor_b, FUN = seq_along)
  }
  d$rep <- as.factor(d$rep)
  
  if (design == "split_plot") {
    if (main_is_col2) {
      d$factor_main <- as.factor(d$factor_a)
      d$factor_sub  <- as.factor(d$factor_b)
    } else {
      d$factor_main <- as.factor(d$factor_b)
      d$factor_sub  <- as.factor(d$factor_a)
    }
  } else {
    d$factor_a <- as.factor(d$factor_a)
    d$factor_b <- as.factor(d$factor_b)
  }
  
  complete_d <- d[!is.na(d[[var]]), ]
  levels_a <- if (design == "split_plot") sort_genotypes(complete_d$factor_main) else sort_genotypes(complete_d$factor_a)
  levels_b <- if (design == "split_plot") sort_genotypes(complete_d$factor_sub) else sort_genotypes(complete_d$factor_b)
  
  a_len <- length(levels_a)
  b_len <- length(levels_b)
  r <- nrow(complete_d) / (a_len * b_len)
  gm <- mean(d[[var]], na.rm = TRUE)
  
  if (design == "crd_2f") {
    model <- lm(as.formula(paste0("`", var, "` ~ factor_a * factor_b")), data = d)
    anova_tab <- anova(model)
    row_names <- rownames(anova_tab)
    
    res_row <- grep("residuals", row_names, ignore.case = TRUE)
    mse_ab <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Mean Sq"]) else NA
    df_ab  <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Df"]) else NA
    mse_a  <- mse_ab; df_a <- df_ab; mse_b <- mse_ab; df_b <- df_ab
    
    a_row  <- grep("^factor_a$", row_names, ignore.case = TRUE)
    b_row  <- grep("^factor_b$", row_names, ignore.case = TRUE)
    ab_row <- grep("factor_a:factor_b|factor_b:factor_a", row_names, ignore.case = TRUE)
    
    p_a  <- if (length(a_row) > 0) anova_tab[a_row[1], "Pr(>F)"] else NA
    p_b  <- if (length(b_row) > 0) anova_tab[b_row[1], "Pr(>F)"] else NA
    p_ab <- if (length(ab_row) > 0) anova_tab[ab_row[1], "Pr(>F)"] else NA
    
    cv_val <- (sqrt(mse_ab) / gm) * 100
    cv_val_ab <- cv_val
    
  } else if (design == "rcbd_2f") {
    model <- lm(as.formula(paste0("`", var, "` ~ rep + factor_a * factor_b")), data = d)
    anova_tab <- anova(model)
    row_names <- rownames(anova_tab)
    
    res_row <- grep("residuals", row_names, ignore.case = TRUE)
    mse_ab <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Mean Sq"]) else NA
    df_ab  <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Df"]) else NA
    mse_a  <- mse_ab; df_a <- df_ab; mse_b <- mse_ab; df_b <- df_ab
    
    a_row  <- grep("^factor_a$", row_names, ignore.case = TRUE)
    b_row  <- grep("^factor_b$", row_names, ignore.case = TRUE)
    ab_row <- grep("factor_a:factor_b|factor_b:factor_a", row_names, ignore.case = TRUE)
    
    p_a  <- if (length(a_row) > 0) anova_tab[a_row[1], "Pr(>F)"] else NA
    p_b  <- if (length(b_row) > 0) anova_tab[b_row[1], "Pr(>F)"] else NA
    p_ab <- if (length(ab_row) > 0) anova_tab[ab_row[1], "Pr(>F)"] else NA
    
    cv_val <- (sqrt(mse_ab) / gm) * 100
    cv_val_ab <- cv_val
    
  } else if (design == "split_plot") {
    model <- lm(as.formula(paste0("`", var, "` ~ rep + factor_main + rep:factor_main + factor_sub + factor_main:factor_sub")), data = d)
    anova_tab <- anova(model)
    row_names <- rownames(anova_tab)
    
    main_row <- grep("^factor_main$", row_names, ignore.case = TRUE)
    sub_row  <- grep("^factor_sub$", row_names, ignore.case = TRUE)
    inter_row <- grep("factor_main:factor_sub|factor_sub:factor_main", row_names, ignore.case = TRUE)
    err_a_row <- grep("rep:factor_main|factor_main:rep", row_names, ignore.case = TRUE)
    res_row   <- grep("residuals", row_names, ignore.case = TRUE)
    
    mse_b  <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Mean Sq"]) else NA
    df_b   <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Df"]) else NA
    mse_ab <- mse_b
    df_ab  <- df_b
    
    mse_a  <- if (length(err_a_row) > 0) unname(anova_tab[err_a_row[1], "Mean Sq"]) else mse_b
    df_a   <- if (length(err_a_row) > 0) unname(anova_tab[err_a_row[1], "Df"]) else df_b
    
    f_val_a  <- if (length(main_row) > 0) anova_tab[main_row[1], "Mean Sq"] / mse_a else NA
    p_a      <- if (length(main_row) > 0 && !is.na(f_val_a) && !is.na(df_a)) pf(f_val_a, anova_tab[main_row[1], "Df"], df_a, lower.tail = FALSE) else NA
    
    f_val_b  <- if (length(sub_row) > 0) anova_tab[sub_row[1], "Mean Sq"] / mse_b else NA
    p_b      <- if (length(sub_row) > 0 && !is.na(f_val_b) && !is.na(df_b)) pf(f_val_b, anova_tab[sub_row[1], "Df"], df_b, lower.tail = FALSE) else NA
    
    f_val_ab <- if (length(inter_row) > 0) anova_tab[inter_row[1], "Mean Sq"] / mse_b else NA
    p_ab     <- if (length(inter_row) > 0 && !is.na(f_val_ab) && !is.na(df_b)) pf(f_val_ab, anova_tab[inter_row[1], "Df"], df_b, lower.tail = FALSE) else NA
    
    cv_val <- (sqrt(mse_a) / gm) * 100     
    cv_val_ab <- (sqrt(mse_b) / gm) * 100  
    
  } else if (design == "strip_plot") {
    model <- lm(as.formula(paste0("`", var, "` ~ rep + factor_a + rep:factor_a + factor_b + rep:factor_b + factor_a:factor_b")), data = d)
    anova_tab <- anova(model)
    row_names <- rownames(anova_tab)
    
    a_row   <- grep("^factor_a$", row_names, ignore.case = TRUE)
    b_row   <- grep("^factor_b$", row_names, ignore.case = TRUE)
    ab_row  <- grep("factor_a:factor_b|factor_b:factor_a", row_names, ignore.case = TRUE)
    err_a_row <- grep("rep:factor_a|factor_a:rep", row_names, ignore.case = TRUE)
    err_b_row <- grep("rep:factor_b|factor_b:rep", row_names, ignore.case = TRUE)
    res_row   <- grep("residuals", row_names, ignore.case = TRUE)
    
    mse_ab <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Mean Sq"]) else NA
    df_ab  <- if (length(res_row) > 0) unname(anova_tab[res_row[1], "Df"]) else NA
    
    mse_a  <- if (length(err_a_row) > 0) unname(anova_tab[err_a_row[1], "Mean Sq"]) else mse_ab
    df_a   <- if (length(err_a_row) > 0) unname(anova_tab[err_a_row[1], "Df"]) else df_ab
    mse_b  <- if (length(err_b_row) > 0) unname(anova_tab[err_b_row[1], "Mean Sq"]) else mse_ab
    df_b   <- if (length(err_b_row) > 0) unname(anova_tab[err_b_row[1], "Df"]) else df_ab
    
    f_val_a  <- if (length(a_row) > 0) anova_tab[a_row[1], "Mean Sq"] / mse_a else NA
    p_a      <- if (length(a_row) > 0 && !is.na(f_val_a) && !is.na(df_a)) pf(f_val_a, anova_tab[a_row[1], "Df"], df_a, lower.tail = FALSE) else NA
    
    f_val_b  <- if (length(b_row) > 0) anova_tab[b_row[1], "Mean Sq"] / mse_b else NA
    p_b      <- if (length(b_row) > 0 && !is.na(f_val_b) && !is.na(df_b)) pf(f_val_b, anova_tab[b_row[1], "Df"], df_b, lower.tail = FALSE) else NA
    
    f_val_ab <- if (length(ab_row) > 0) anova_tab[ab_row[1], "Mean Sq"] / mse_ab else NA
    p_ab     <- if (length(ab_row) > 0 && !is.na(f_val_ab) && !is.na(df_ab)) pf(f_val_ab, anova_tab[ab_row[1], "Df"], df_ab, lower.tail = FALSE) else NA
    
    cv_val <- (sqrt(mse_a) / gm) * 100
    cv_val_ab <- (sqrt(mse_ab) / gm) * 100
  }
  
  sig_a <- get_signif_code(p_a)
  sig_b <- get_signif_code(p_b)
  sig_ab <- get_signif_code(p_ab)
  
  sem_a <- sqrt(mse_a / (r * b_len))
  sem_b <- sqrt(mse_b / (r * a_len))
  sem_ab <- sqrt(mse_ab / r)
  
  if (design == "split_plot") {
    lsd_obj_a <- LSD.test(d[[var]], d$factor_main, df_a, mse_a, console = FALSE)
    lsd_val_a <- lsd_obj_a$statistics$LSD
    lsd_obj_b <- LSD.test(d[[var]], d$factor_sub, df_b, mse_b, console = FALSE)
    lsd_val_b <- lsd_obj_b$statistics$LSD
    
    duncan_obj_a <- duncan.test(d[[var]], d$factor_main, df_a, mse_a, console = FALSE)
    duncan_obj_b <- duncan.test(d[[var]], d$factor_sub, df_b, mse_b, console = FALSE)
  } else if (design == "strip_plot") {
    lsd_obj_a <- LSD.test(d[[var]], d$factor_a, df_a, mse_a, console = FALSE)
    lsd_val_a <- lsd_obj_a$statistics$LSD
    lsd_obj_b <- LSD.test(d[[var]], d$factor_b, df_b, mse_b, console = FALSE)
    lsd_val_b <- lsd_obj_b$statistics$LSD
    
    duncan_obj_a <- duncan.test(d[[var]], d$factor_a, df_a, mse_a, console = FALSE)
    duncan_obj_b <- duncan.test(d[[var]], d$factor_b, df_b, mse_b, console = FALSE)
  } else {
    lsd_obj_a <- LSD.test(model, "factor_a", DFerror = df_a, MSerror = mse_a, console = FALSE)
    lsd_val_a <- lsd_obj_a$statistics$LSD
    lsd_obj_b <- LSD.test(model, "factor_b", DFerror = df_b, MSerror = mse_b, console = FALSE)
    lsd_val_b <- lsd_obj_b$statistics$LSD
    
    duncan_obj_a <- duncan.test(model, "factor_a", DFerror = df_a, MSerror = mse_a, console = FALSE)
    duncan_obj_b <- duncan.test(model, "factor_b", DFerror = df_b, MSerror = mse_b, console = FALSE)
  }
  
  groups_a <- duncan_obj_a$groups
  groups_a$level <- as.character(rownames(groups_a))
  groups_a <- groups_a[match(levels_a, groups_a$level), ]
  
  groups_b <- duncan_obj_b$groups
  groups_b$level <- as.character(rownames(groups_b))
  groups_b <- groups_b[match(levels_b, groups_b$level), ]
  
  vals_a <- unname(if (!is.na(p_a) && p_a < 0.05) paste0(format(round(groups_a[[1]], 2), nsmall = 2), as.character(groups_a[[2]])) else format(round(groups_a[[1]], 2), nsmall = 2))
  vals_b <- unname(if (!is.na(p_b) && p_b < 0.05) paste0(format(round(groups_b[[1]], 2), nsmall = 2), as.character(groups_b[[2]])) else format(round(groups_b[[1]], 2), nsmall = 2))
  
  if (design == "split_plot") {
    d$interaction_col <- interaction(d$factor_main, d$factor_sub, sep = " : ")
  } else {
    d$interaction_col <- interaction(d$factor_a, d$factor_b, sep = " : ")
  }
  
  lsd_int <- LSD.test(d[[var]], d$interaction_col, df_ab, mse_ab, console = FALSE)
  grp_int <- lsd_int$groups
  grp_int$comb <- rownames(grp_int)
  
  comb_grid <- expand.grid(factor_b = levels_b, factor_a = levels_a)
  comb_grid <- comb_grid[, c("factor_a", "factor_b")]
  comb_grid$match_key <- paste0(comb_grid$factor_a, " : ", comb_grid$factor_b)
  
  grp_int_sorted <- grp_int[match(comb_grid$match_key, rownames(grp_int)), ]
  comb_names <- paste0(comb_grid$factor_a, " x ", comb_grid$factor_b)
  
  vals_ab <- unname(if (!is.na(p_ab) && p_ab < 0.05) {
    paste0(format(round(grp_int_sorted[[1]], 2), nsmall = 2), as.character(grp_int_sorted$groups))
  } else {
    format(round(grp_int_sorted[[1]], 2), nsmall = 2)
  })
  
  lsd_val_ab <- qt(0.975, df = df_ab) * sqrt(2 * mse_ab / r)
  
  return(list(
    vals_a = vals_a, means_a = unname(groups_a[[1]]), sem_a = unname(sem_a), sig_a = sig_a, lsd_val_a = unname(lsd_val_a), letters_a = unname(as.character(groups_a[[2]])),
    vals_b = vals_b, means_b = unname(groups_b[[1]]), sem_b = unname(sem_b), sig_b = sig_b, lsd_val_b = unname(lsd_val_b), letters_b = unname(as.character(groups_b[[2]])),
    comb_names = comb_names, vals_ab = vals_ab, means_ab = unname(grp_int_sorted[[1]]), letters_ab = unname(as.character(grp_int_sorted[[2]])),
    sem_ab = unname(sem_ab), lsd_val_ab = unname(lsd_val_ab), cv_val = unname(cv_val), cv_val_ab = unname(cv_val_ab), sig_ab = sig_ab, gm = unname(gm),
    levels_a = levels_a, levels_b = levels_b,
    df_ab = df_ab, mse_ab = mse_ab
  ))
}

compute_custom_errors <- function(df, var, group_cols, type, lsd_val = NA, pooled_sem = NA) {
  df <- as.data.frame(df)
  means <- aggregate(as.formula(paste0("`", var, "` ~ ", paste(group_cols, collapse = "+"))), data = df, FUN = mean, na.rm = TRUE)
  sds <- aggregate(as.formula(paste0("`", var, "` ~ ", paste(group_cols, collapse = "+"))), data = df, FUN = sd, na.rm = TRUE)
  ns <- aggregate(as.formula(paste0("`", var, "` ~ ", paste(group_cols, collapse = "+"))), data = df, FUN = length)
  
  means[[var]] <- unname(means[[var]])
  sds[[var]] <- unname(sds[[var]])
  ns[[var]] <- unname(ns[[var]])
  
  m <- merge(means, sds, by = group_cols, suffixes = c(".mean", ".sd"))
  m <- merge(m, ns, by = group_cols)
  names(m)[(ncol(m)-2):ncol(m)] <- c("Mean", "SD", "N")
  
  m$sem <- if (length(pooled_sem) > 0 && !is.na(pooled_sem[1])) rep(unname(pooled_sem[1]), nrow(m)) else m$SD / sqrt(m$N)
  m$ci <- qt(0.975, df = m$N - 1) * m$sem
  m$lsd <- if (length(lsd_val) > 0 && !is.na(lsd_val[1])) rep(unname(lsd_val[1]), nrow(m)) else rep(NA, nrow(m))
  
  m$ErrLimit <- switch(type,
                       "sd" = m$SD,
                       "sem" = m$sem,
                       "ci" = m$ci,
                       "lsd" = m$lsd)
  return(m)
}

get_response_parameters <- function(d, design_type) {
  names(d) <- tolower(trimws(names(d)))
  is_2factor <- design_type %in% c("rcbd_2f", "crd_2f", "split_plot", "strip_plot")
  
  if (is_2factor) {
    exclude_cols <- names(d)[1:3] 
  } else {
    exclude_cols <- c("rep", "block", "sl. no.", "s.n.", "id", "sl.no", "serial")
    potential_names <- c("genotype", "genotypes", "variety", "varieties", "treatment", "treatments", "trt", "line", "lines", "strain", "strains", "cultivar", "cultivars", "hybrid", "hybrids")
    match_idx <- which(names(d) %in% potential_names)
    if (length(match_idx) > 0) {
      exclude_cols <- c(exclude_cols, names(d)[match_idx[1]])
    } else {
      exclude_cols <- c(exclude_cols, names(d)[1])
    }
  }
  
  numeric_cols <- names(d)[sapply(d, is.numeric)]
  params <- setdiff(numeric_cols, tolower(trimws(exclude_cols)))
  return(toupper(params))
}

get_treatment_col <- function(d, design_type) {
  names(d) <- tolower(trimws(names(d)))
  is_2factor <- design_type %in% c("rcbd_2f", "crd_2f", "split_plot", "strip_plot")
  
  if (is_2factor) {
    return(names(d)[2])
  } else {
    potential_names <- c("genotype", "genotypes", "variety", "varieties", "treatment", "treatments", "trt", "line", "lines", "strain", "strains", "cultivar", "cultivars", "hybrid", "hybrids")
    match_idx <- which(names(d) %in% potential_names)
    if (length(match_idx) > 0) {
      return(names(d)[match_idx[1]])
    } else {
      exclude_cols <- c("rep", "block", "sl. no.", "s.n.", "id", "sl.no", "serial")
      valid_cols <- setdiff(names(d), exclude_cols)
      if (length(valid_cols) > 0) return(valid_cols[1]) else return(names(d)[1])
    }
  }
}

# ==============================================================================
# GENERALIZED EXCEL & PREVIEW WRITING ENGINES
# ==============================================================================

analyze_and_save_1factor_generalized <- function(file1_path, file2_path = NULL, file1_name, file2_name = NULL, output_path, year1_label = NULL, year2_label = NULL, design = "rcbd") {
  if (!is.null(file2_path) && is.character(file2_path) && tolower(trimws(file2_path)) == "null") file2_path <- NULL
  single_year <- is.null(file2_path)
  
  d1 <- read_any_file(file1_path, file1_name)
  d1 <- standardize_names(d1)
  
  exclude_cols <- c("rep", "block", "genotype", "sl. no.", "s.n.", "id", "sl.no", "serial")
  
  wb <- createWorkbook()
  addWorksheet(wb, "Analysis")
  
  if (single_year) {
    common_genotypes <- sort_genotypes(d1$genotype)
    params <- setdiff(names(d1), exclude_cols)
  } else {
    d2 <- read_any_file(file2_path, file2_name)
    d2 <- standardize_names(d2)
    
    common_genotypes <- sort_genotypes(intersect(unique(d1$genotype), unique(d2$genotype)))
    if (length(common_genotypes) == 0) stop("Error: No matching genotypes found.")
    d1 <- d1[d1$genotype %in% common_genotypes, ]
    d2 <- d2[d2$genotype %in% common_genotypes, ]
    params <- intersect(names(d1), names(d2))
    params <- setdiff(params, exclude_cols)
  }
  
  final_df_list <- list()
  
  for (i in seq_along(params)) {
    var <- params[i]
    r1 <- get_results_1factor(d1, var, design = design)
    r2 <- if (!single_year) get_results_1factor(d2, var, design = design) else NULL
    
    comp_df <- construct_1factor_rows(r1, r2, single_year, var, design, common_genotypes)
    
    if (i == 1) {
      final_df_list[[1]] <- comp_df
    } else {
      final_df_list[[i]] <- comp_df[, -1, drop = FALSE]
    }
  }
  
  final_sheet_df <- do.call(cbind, final_df_list)
  
  # Set starting offset to prevent header overwrites
  start_row <- if (single_year) 2 else 4
  writeData(wb, sheet = 1, x = final_sheet_df, startCol = 1, startRow = start_row, colNames = FALSE)
  
  if (single_year) {
    writeData(wb, sheet = 1, x = "Treatments", startCol = 1, startRow = 1)
    for(i in seq_along(params)) {
      writeData(wb, sheet = 1, x = toupper(params[i]), startCol = i+1, startRow = 1)
    }
  } else {
    writeData(wb, sheet = 1, x = "Treatments", startCol = 1, startRow = 3)
    for(i in seq_along(params)) {
      start_col <- (i - 1) * 3 + 2
      mergeCells(wb, sheet = 1, cols = start_col:(start_col+2), rows = 1)
      writeData(wb, sheet = 1, x = toupper(params[i]), startCol = start_col, startRow = 1)
      writeData(wb, sheet = 1, x = year1_label, startCol = start_col, startRow = 2)
      writeData(wb, sheet = 1, x = year2_label, startCol = start_col + 1, startRow = 2)
      writeData(wb, sheet = 1, x = "Pooled", startCol = start_col + 2, startRow = 2)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col, startRow = 3)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col + 1, startRow = 3)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col + 2, startRow = 3)
    }
  }
  
  total_cols <- ncol(final_sheet_df)
  total_rows <- nrow(final_sheet_df) + start_row - 1
  
  bold_left <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold", halign = "left")
  bold_center <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold", halign = "center")
  center_data <- createStyle(fontName = "Arial", fontSize = 10, halign = "center")
  
  # Configured dividers to medium/bold border thickness
  border_top_style <- createStyle(border = "Top", borderColour = "black", borderStyle = "medium")
  border_bottom_style <- createStyle(border = "Bottom", borderColour = "black", borderStyle = "medium")
  border_double_bottom <- createStyle(border = "Bottom", borderColour = "black", borderStyle = "double")
  
  labels_col <- final_sheet_df[, 1]
  
  bold_rows <- which(grepl("F Test|SEm|LSD|CV|Grand Mean|min|max|Mean", labels_col, ignore.case = TRUE)) + start_row - 1
  border_top_rows <- which(grepl("min|F Test", labels_col, ignore.case = TRUE)) + start_row - 1
  border_bottom_rows <- which(grepl("Mean|Grand Mean|CV", labels_col, ignore.case = TRUE)) + start_row - 1
  border_double_bottom_rows <- which(grepl("Grand Mean|-------------------------", labels_col)) + start_row - 1
  
  addStyle(wb, sheet = 1, style = bold_left, rows = 1:total_rows, cols = 1, gridExpand = TRUE)
  addStyle(wb, sheet = 1, style = center_data, rows = start_row:total_rows, cols = 2:total_cols, gridExpand = TRUE)
  
  if (single_year) {
    addStyle(wb, sheet = 1, style = bold_center, rows = 1, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_top_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_bottom_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  } else {
    addStyle(wb, sheet = 1, style = bold_center, rows = 1:3, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_top_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_bottom_style, rows = 3, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  }
  
  for (r in bold_rows) addStyle(wb, sheet = 1, style = bold_center, rows = r, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_top_rows) addStyle(wb, sheet = 1, style = border_top_style, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_bottom_rows) addStyle(wb, sheet = 1, style = border_bottom_style, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_double_bottom_rows) addStyle(wb, sheet = 1, style = border_double_bottom, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  
  saveWorkbook(wb, output_path, overwrite = TRUE)
  return(final_sheet_df)
}

run_2factor_generalized <- function(file1_path, file2_path = NULL, file1_name, file2_name = NULL, export_file, design = "rcbd_2f", main_is_col2 = TRUE, year1_label = NULL, year2_label = NULL) {
  if (!is.null(file2_path) && is.character(file2_path) && tolower(trimws(file2_path)) == "null") file2_path <- NULL
  single_year <- is.null(file2_path)
  
  d1 <- read_any_file(file1_path, file1_name)
  raw_headers1 <- names(d1)
  
  # Store original column names before positional standardisation
  factor_a_col_name <- if (length(raw_headers1) >= 2) raw_headers1[2] else "Factor A"
  factor_b_col_name <- if (length(raw_headers1) >= 3) raw_headers1[3] else "Factor B"
  
  d1 <- standardize_2factor_names(d1)
  raw_headers1_std <- names(d1)
  
  if (single_year) {
    params <- raw_headers1_std[4:length(raw_headers1_std)]
  } else {
    d2 <- read_any_file(file2_path, file2_name)
    d2 <- standardize_2factor_names(d2)
    raw_headers2_std <- names(d2)
    
    levels_a_common <- sort_genotypes(intersect(unique(as.character(d1$factor_a)), unique(as.character(d2$factor_a))))
    levels_b_common <- sort_genotypes(intersect(unique(as.character(d1$factor_b)), unique(as.character(d2$factor_b))))
    
    d1 <- d1[d1$factor_a %in% levels_a_common & d1$factor_b %in% levels_b_common, ]
    d2 <- d2[d2$factor_a %in% levels_a_common & d2$factor_b %in% levels_b_common, ]
    params <- intersect(raw_headers1_std[4:length(raw_headers1_std)], raw_headers2_std[4:length(raw_headers2_std)])
  }
  
  final_df_list <- list()
  
  for (i in seq_along(params)) {
    var <- params[i]
    r1 <- get_results_2factor_updated(d1, var, design, main_is_col2)
    r2 <- if (!single_year) get_results_2factor_updated(d2, var, design, main_is_col2) else NULL
    
    comp_df <- construct_2factor_rows(r1, r2, single_year, var, factor_a_col_name, factor_b_col_name, design)
    
    if (i == 1) {
      final_df_list[[1]] <- comp_df
    } else {
      final_df_list[[i]] <- comp_df[, -1, drop = FALSE]
    }
  }
  
  final_sheet_df <- do.call(cbind, final_df_list)
  
  wb <- createWorkbook()
  addWorksheet(wb, "Analysis")
  
  # Set starting offset to prevent headers from overwriting Row 1 of data (Factor A title)
  start_row <- if (single_year) 2 else 4
  writeData(wb, sheet = 1, x = final_sheet_df, startCol = 1, startRow = start_row, colNames = FALSE)
  
  if (single_year) {
    writeData(wb, sheet = 1, x = "Treatments", startCol = 1, startRow = 1)
    for(i in seq_along(params)) {
      writeData(wb, sheet = 1, x = toupper(params[i]), startCol = i+1, startRow = 1)
    }
  } else {
    writeData(wb, sheet = 1, x = "Treatments", startCol = 1, startRow = 3)
    for(i in seq_along(params)) {
      start_col <- (i - 1) * 3 + 2
      mergeCells(wb, sheet = 1, cols = start_col:(start_col+2), rows = 1)
      writeData(wb, sheet = 1, x = toupper(params[i]), startCol = start_col, startRow = 1)
      writeData(wb, sheet = 1, x = year1_label, startCol = start_col, startRow = 2)
      writeData(wb, sheet = 1, x = year2_label, startCol = start_col + 1, startRow = 2)
      writeData(wb, sheet = 1, x = "Pooled", startCol = start_col + 2, startRow = 2)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col, startRow = 3)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col + 1, startRow = 3)
      writeData(wb, sheet = 1, x = "Mean", startCol = start_col + 2, startRow = 3)
    }
  }
  
  total_cols <- ncol(final_sheet_df)
  total_rows <- nrow(final_sheet_df) + start_row - 1
  
  bold_left <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold", halign = "left")
  bold_center <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold", halign = "center")
  center_data <- createStyle(fontName = "Arial", fontSize = 10, halign = "center")
  
  # Upgraded line styling from thin to bold/medium thickness
  border_top_style <- createStyle(border = "Top", borderColour = "black", borderStyle = "medium")
  border_bottom_style <- createStyle(border = "Bottom", borderColour = "black", borderStyle = "medium")
  border_double_bottom <- createStyle(border = "Bottom", borderColour = "black", borderStyle = "double")
  
  labels_col <- final_sheet_df[, 1]
  
  # Find indices of CV row to clear borders around it
  cv_idxs <- which(grepl("^CV", labels_col, ignore.case = TRUE))
  lsd_before_cv_idxs <- cv_idxs - 1  # Get LSD row directly above CV
  
  # Bold styling remains for critical summaries
  bold_rows <- which(grepl("Factor A|Factor B|Interaction|F Test|SEm|LSD|CV|Grand Mean", labels_col, ignore.case = TRUE)) + start_row - 1
  
  # Set top borders
  border_top_rows <- which(grepl("Factor A|Factor B|Interaction|F Test", labels_col, ignore.case = TRUE)) + start_row - 1
  
  # Exclude CV bottom border and the LSD row bottom border right above CV
  all_bottom_candidates <- which(grepl("LSD|CV|Grand Mean", labels_col, ignore.case = TRUE))
  exclude_bottom_idxs <- c(cv_idxs, lsd_before_cv_idxs)
  border_bottom_rows_indices <- setdiff(all_bottom_candidates, exclude_bottom_idxs)
  border_bottom_rows <- border_bottom_rows_indices + start_row - 1
  
  # Set double bottom borders
  border_double_bottom_rows <- which(labels_col == "Grand Mean") + start_row - 1
  
  addStyle(wb, sheet = 1, style = bold_left, rows = 1:total_rows, cols = 1, gridExpand = TRUE)
  addStyle(wb, sheet = 1, style = center_data, rows = start_row:total_rows, cols = 2:total_cols, gridExpand = TRUE)
  
  if (single_year) {
    addStyle(wb, sheet = 1, style = bold_center, rows = 1, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_top_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_bottom_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  } else {
    addStyle(wb, sheet = 1, style = bold_center, rows = 1:3, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_top_style, rows = 1, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sheet = 1, style = border_bottom_style, rows = 3, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  }
  
  for (r in bold_rows) addStyle(wb, sheet = 1, style = bold_center, rows = r, cols = 2:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_top_rows) addStyle(wb, sheet = 1, style = border_top_style, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_bottom_rows) addStyle(wb, sheet = 1, style = border_bottom_style, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  for (r in border_double_bottom_rows) addStyle(wb, sheet = 1, style = border_double_bottom, rows = r, cols = 1:total_cols, gridExpand = TRUE, stack = TRUE)
  
  saveWorkbook(wb, export_file, overwrite = TRUE)
  return(final_sheet_df)
}


# ==============================================================================
# WEB APP USER INTERFACE (UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("Agricultural Statistical Suite & Interactive Plotting Portal"),
  sidebarLayout(
    sidebarPanel(
      selectInput("design_type", "Select Experimental Design:",
                  choices = c("1-Factor RCBD" = "rcbd_1f", 
                              "2-Factor RCBD" = "rcbd_2f",
                              "1-Factor CRD" = "crd_1f",
                              "2-Factor CRD" = "crd_2f",
                              "Split-Plot Design" = "split_plot",
                              "Strip-Plot Design" = "strip_plot",
                              "Alpha Lattice Design" = "alpha_lattice")),
      
      radioButtons("years", "Select Duration:", choices = c("1 Year" = "1", "2 Years" = "2")),
      fileInput("file1", "Upload File (.xlsx, .xls, .xlsm, .csv):", accept = c(".xlsx", ".xls", ".xlsm", ".csv")),
      
      conditionalPanel(
        condition = "input.years == '2'",
        fileInput("file2", "Upload Year 2 File (.xlsx, .xls, .xlsm, .csv):", accept = c(".xlsx", ".xls", ".xlsm", ".csv")),
        textInput("year1_custom_label", "Label for Year 1 (Optional):", placeholder = "Defaults to filename"),
        textInput("year2_custom_label", "Label for Year 2 (Optional):", placeholder = "Defaults to filename")
      ),
      
      conditionalPanel(
        condition = "input.design_type == 'alpha_lattice'",
        selectInput("alpha_method", "Alpha Lattice Analysis Method:",
                    choices = c("Adjusted (Intra-Block Analysis)" = "alpha_adj", "Unadjusted (Standard RCBD)" = "alpha_unadj"))
      ),
      
      conditionalPanel(
        condition = "input.design_type == 'split_plot'",
        selectInput("split_importance", "Select Factor of Greater Importance (Sub-plot):",
                    choices = c("Factor in Column 3 (Factor B)" = "col3", "Factor in Column 2 (Factor A)" = "col2"))
      ),
      
      actionButton("run_analysis", "Run Analysis", class = "btn-primary", style = "width: 100%; margin-top: 10px;")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Table Results & Status",
                 br(),
                 h4("Analysis Logging & Status"),
                 verbatimTextOutput("status_message"),
                 br(),
                 uiOutput("download_ui"),
                 br(),
                 h4("Analysis Preview (Styled Table)"),
                 tableOutput("preview_table")),
        
        tabPanel("Visualizations",
                 br(),
                 conditionalPanel(
                   condition = "output.analysis_complete_flag",
                   tabsetPanel(
                     tabPanel("Bar Charts",
                              br(),
                              sidebarLayout(
                                sidebarPanel(
                                  uiOutput("param_selector_ui"),
                                  selectInput("error_bar_type", "Error Bars Represent:",
                                              choices = c("Standard Error of Mean (SEM)" = "sem",
                                                          "Standard Deviation (SD)" = "sd",
                                                          "95% Confidence Interval (95% CI)" = "ci",
                                                          "Least Significant Difference (LSD)" = "lsd"),
                                              selected = "sem"),
                                  checkboxInput("ylim_zero", "Force Y-Axis to start at 0", value = FALSE),
                                  conditionalPanel(
                                    condition = "['rcbd_2f', 'crd_2f', 'split_plot', 'strip_plot'].indexOf(input.design_type) >= 0",
                                    radioButtons("two_factor_plot_type", "Plot Type:",
                                                 choices = c("Factor A Main Effect" = "fact_a",
                                                             "Factor B Main Effect" = "fact_b",
                                                             "Interaction (Factor A x Factor B)" = "interaction"))
                                  ),
                                  p(tags$b("Downloads (High-Resolution / Editable):")),
                                  downloadButton("download_bar", "Download Bar Chart (PNG)", class = "btn-info", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_bar_svg", "Download Vector SVG (Fully Editable)", class = "btn-warning", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_bar_pptx", "Download Editable PowerPoint Slide", class = "btn-success", style="margin-bottom:5px; width:100%;")
                                ),
                                mainPanel(
                                  plotOutput("bar_chart_output", height = "500px")
                                )
                              )
                     ),
                     tabPanel("Bivariate Relationship (Regression)",
                              br(),
                              sidebarLayout(
                                sidebarPanel(
                                  uiOutput("bivariate_x_ui"),
                                  uiOutput("bivariate_y_ui"),
                                  p(tags$b("Downloads (High-Resolution / Editable):")),
                                  downloadButton("download_biv", "Download Plot (PNG)", class = "btn-info", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_biv_svg", "Download Vector SVG (Fully Editable)", class = "btn-warning", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_biv_pptx", "Download Editable PowerPoint Slide", class = "btn-success", style="margin-bottom:5px; width:100%;")
                                ),
                                mainPanel(
                                  plotOutput("bivariate_relationship_output", height = "500px")
                                )
                              )
                     ),
                     tabPanel("Correlation Heatmap",
                              br(),
                              sidebarLayout(
                                sidebarPanel(
                                  p("Choose which treatments and variables to include in the correlation analysis:"),
                                  uiOutput("corr_treatments_ui"),
                                  uiOutput("corr_params_ui"),
                                  p(tags$b("Downloads (High-Resolution / Editable):")),
                                  downloadButton("download_corr", "Download Heatmap (PNG)", class = "btn-info", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_corr_svg", "Download Vector SVG (Fully Editable)", class = "btn-warning", style="margin-bottom:5px; width:100%;"),
                                  downloadButton("download_corr_pptx", "Download Editable PowerPoint Slide", class = "btn-success", style="margin-bottom:5px; width:100%;")
                                ),
                                mainPanel(
                                  plotOutput("correlation_heatmap_output", height = "500px")
                                )
                              )
                     )
                   )
                 ),
                 conditionalPanel(
                   condition = "!output.analysis_complete_flag",
                   h4("Please upload your data and click 'Run Analysis' to unlock visualizations.")
                 )),
        
        tabPanel("Data Formatting Guide",
                 br(),
                 h3("Spreadsheet Templates by Design"),
                 p("To prevent analysis crashes, arrange your columns exactly as detailed below. First letters or all letters of key headers can be capital or small (Case-insensitive matching supported)."),
                 
                 h4("1) 1-Factor RCBD / CRD Layout"),
                 p("Acceptable treatment header names: ", tags$b("genotype, treatment, treatments, genotype, genotypes, varieties, variety, trt, variety, trt, line, lines, strain, cultivar, hybrid"), " etc."),
                 p("Acceptable replication header names: ", tags$b("rep, replication")),
                 tags$table(class="table table-bordered",
                            tags$thead(
                              tags$tr(tags$th("genotype"), tags$th("rep"), tags$th("yield"), tags$th("plant_height"), tags$th("..."))
                            ),
                            tags$tbody(
                              tags$tr(tags$td("Genotype_1"), tags$td("1"), tags$td("4.5"), tags$td("120"), tags$td("...")),
                              tags$tr(tags$td("Genotype_1"), tags$td("2"), tags$td("4.2"), tags$td("122"), tags$td("...")),
                              tags$tr(tags$td("Genotype_2"), tags$td("1"), tags$td("5.1"), tags$td("135"), tags$td("..."))
                            )
                 ),
                 
                 h4("2) Alpha Lattice Design Layout"),
                 tags$table(class="table table-bordered",
                            tags$thead(
                              tags$tr(tags$th("rep"), tags$th("block"), tags$th("genotype"), tags$th("yield"), tags$th("..."))
                            ),
                            tags$tbody(
                              tags$tr(tags$td("1"), tags$td("1"), tags$td("G01"), tags$td("3.8"), tags$td("...")),
                              tags$tr(tags$td("1"), tags$td("1"), tags$td("G02"), tags$td("4.1"), tags$td("...")),
                              tags$tr(tags$td("1"), tags$td("2"), tags$td("G03"), tags$td("3.2"), tags$td("..."))
                            )
                 ),
                 
                 h4("3) 2-Factor Designs (RCBD, CRD, Split-Plot, Strip-Plot) Layout"),
                 p(tags$b("Crucial Note:"), " The calculation engines rely strictly on column sequence for these designs. Column 1 must be Replications, Column 2 must be Factor A, and Column 3 must be Factor B."),
                 tags$table(class="table table-bordered",
                            tags$thead(
                              tags$tr(tags$th("rep (Col 1)"), tags$th("tillage (Col 2 - Factor A)"), tags$th("nitrogen (Col 3 - Factor B)"), tags$th("height (Col 4)"), tags$th("yield (Col 5)"))
                            ),
                            tags$tbody(
                              tags$tr(tags$td("1"), tags$td("Conventional"), tags$td("0"), tags$td("115"), tags$td("3.2")),
                              tags$tr(tags$td("1"), tags$td("Conventional"), tags$td("100"), tags$td("130"), tags$td("4.5")),
                              tags$tr(tags$td("2"), tags$td("Conventional"), tags$td("0"), tags$td("112"), tags$td("3.1"))
                            )
                 )
        )
      )
    )
  )
)

# ==============================================================================
# SERVER CONTROLLER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  results <- reactiveValues(file_path = NULL, success = FALSE, log = "Ready to start. Please upload your files.", d1_raw = NULL, design_used = NULL, output_df = NULL)
  
  choices_mapping <- c("1-Factor RCBD" = "rcbd_1f", "2-Factor RCBD" = "rcbd_2f", "1-Factor CRD" = "crd_1f", "2-Factor CRD" = "crd_2f", "Split-Plot" = "split_plot", "Strip-Plot" = "strip_plot", "Alpha Lattice" = "alpha_lattice")
  
  output$analysis_complete_flag <- reactive({ results$success })
  outputOptions(output, "analysis_complete_flag", suspendWhenHidden = FALSE)
  
  data_y1 <- reactive({
    req(input$file1)
    read_any_file(input$file1$datapath, input$file1$name)
  })
  
  # ==============================================================================
  # DYNAMIC CONTROL GENERATORS
  # ==============================================================================
  output$param_selector_ui <- renderUI({
    req(data_y1(), input$design_type)
    params <- get_response_parameters(data_y1(), input$design_type)
    selectInput("selected_plot_param", "Select Parameter to Plot:", choices = params)
  })
  
  output$bivariate_x_ui <- renderUI({
    req(data_y1(), input$design_type)
    params <- get_response_parameters(data_y1(), input$design_type)
    selected_val <- if (length(params) > 0) params[1] else NULL
    selectInput("bivariate_x", "Select Independent Variable (X-axis):", 
                choices = params, selected = selected_val)
  })
  
  output$bivariate_y_ui <- renderUI({
    req(data_y1(), input$design_type)
    params <- get_response_parameters(data_y1(), input$design_type)
    sel <- if (length(params) >= 2) params[2] else if (length(params) > 0) params[1] else NULL
    selectInput("bivariate_y", "Select Dependent Variable (Y-axis):", 
                choices = params, selected = sel)
  })
  
  output$corr_treatments_ui <- renderUI({
    req(data_y1(), input$design_type)
    d <- data_y1()
    if (input$design_type %in% c("rcbd_1f", "crd_1f", "alpha_lattice")) {
      d <- standardize_names(d)
      trt_col <- "genotype"
    } else {
      d <- standardize_2factor_names(d)
      trt_col <- "factor_a"
    }
    treatment_choices <- sort_genotypes(d[[trt_col]])
    selected_choices <- if (length(treatment_choices) > 0) treatment_choices else NULL
    filter_label <- paste0("Limit Correlation to specific Levels of ", toupper(trt_col), ":")
    selectInput("corr_treatments_filter", filter_label, 
                choices = treatment_choices, selected = selected_choices, multiple = TRUE)
  })
  
  output$corr_params_ui <- renderUI({
    req(data_y1(), input$design_type)
    params <- get_response_parameters(data_y1(), input$design_type)
    
    selected_val <- if (length(params) > 0) params[1:min(5, length(params))] else NULL
    selectInput("corr_params_select", "Select Variables to Correlate (Choose 2 or more):", 
                choices = params, selected = selected_val, multiple = TRUE)
  })
  
  observeEvent(input$run_analysis, {
    results$success <- FALSE
    results$file_path <- NULL
    results$log <- "Processing calculations... Please wait."
    
    if (is.null(input$file1)) {
      results$log <- "Error: Please upload at least the Year 1 / Excel file."
      return()
    }
    
    f1_path <- input$file1$datapath
    f2_path <- NULL
    
    results$d1_raw <- read_any_file(f1_path, input$file1$name)
    results$design_used <- input$design_type
    
    year1_name <- if (!is.null(input$year1_custom_label) && trimws(input$year1_custom_label) != "") trimws(input$year1_custom_label) else tools::file_path_sans_ext(input$file1$name)
    year2_name <- NULL
    if (input$years == "2") {
      if (is.null(input$file2)) {
        results$log <- "Error: 2 Years selected, but no Year 2 file uploaded."
        return()
      }
      f2_path <- input$file2$datapath
      year2_name <- if (!is.null(input$year2_custom_label) && trimws(input$year2_custom_label) != "") trimws(input$year2_custom_label) else tools::file_path_sans_ext(input$file2$name)
    }
    
    temp_out <- tempfile(fileext = ".xlsx")
    
    tryCatch({
      if (input$design_type %in% c("rcbd_1f", "crd_1f", "alpha_lattice")) {
        design_param <- if (input$design_type == "rcbd_1f") "rcbd" else if (input$design_type == "crd_1f") "crd" else input$alpha_method
        formatted_df <- analyze_and_save_1factor_generalized(
          file1_path = f1_path, file2_path = f2_path, 
          file1_name = input$file1$name, file2_name = if (input$years == "2") input$file2$name else NULL, 
          output_path = temp_out, year1_label = year1_name, year2_label = year2_name, design = design_param
        )
        results$file_path <- temp_out
        results$output_df <- formatted_df
        results$success <- TRUE
        design_name <- names(choices_mapping[choices_mapping == input$design_type])
        results$log <- paste("Success!", design_name, "analysis completed.")
      } else if (input$design_type %in% c("rcbd_2f", "crd_2f", "split_plot", "strip_plot")) {
        main_is_col2_param <- if (input$design_type == "split_plot") (input$split_importance == "col3") else TRUE
        formatted_df <- run_2factor_generalized(
          file1_path = f1_path, file2_path = f2_path, 
          file1_name = input$file1$name, file2_name = if (input$years == "2") input$file2$name else NULL, 
          export_file = temp_out, design = input$design_type, main_is_col2 = main_is_col2_param, year1_label = year1_name, year2_label = year2_name
        )
        results$file_path <- temp_out
        results$output_df <- formatted_df
        results$success <- TRUE
        design_name <- names(choices_mapping[choices_mapping == input$design_type])
        results$log <- paste("Success!", design_name, "analysis completed.")
      }
    }, error = function(e) {
      results$log <- paste("Analysis Error:", e$message)
    })
  })
  
  output$status_message <- renderText({ results$log })
  
  output$preview_table <- renderTable({
    req(results$success, results$output_df)
    results$output_df
  }, sanitize.text.function = function(x) x) 
  
  output$download_ui <- renderUI({ if (results$success) downloadButton("download_data", "Download Formatted Excel Results", class = "btn-success") })
  
  output$download_data <- downloadHandler(
    filename = function() { if (input$design_type %in% c("rcbd_1f", "crd_1f", "alpha_lattice")) "Result_1Factor_Output.xlsx" else "Result_2Factor_Output.xlsx" },
    content = function(file) { file.copy(results$file_path, file) }
  )
  
  # ==============================================================================
  # DYNAMIC VISUALIZATION RENDERING LOGIC
  # ==============================================================================
  make_bar_plot <- reactive({
    req(results$success, results$d1_raw, input$selected_plot_param, input$error_bar_type)
    d <- results$d1_raw
    d <- as.data.frame(d)
    
    design <- results$design_used
    
    if (design %in% c("rcbd_1f", "crd_1f", "alpha_lattice")) {
      d <- standardize_names(d)
      var <- tolower(input$selected_plot_param)
      d[[var]] <- as.numeric(as.character(d[[var]]))
      
      if (!"rep" %in% names(d) || all(is.na(d$rep))) {
        d$rep <- ave(1:nrow(d), d$genotype, FUN = seq_along)
      }
      
      design_param <- if (design == "rcbd_1f") "rcbd" else if (design == "crd_1f") "crd" else input$alpha_method
      
      res <- tryCatch({
        get_results_1factor(d, var, design = design_param)
      }, error = function(e) {
        list(
          means = ave(d[[var]], d$genotype, FUN = function(x) mean(x, na.rm = TRUE)), 
          letters = rep("", length(unique(d$genotype))), 
          sem = 0, p_text = "ns", lsd = 0, cv = 0, gm = mean(d[[var]], na.rm = TRUE)
        )
      })
      
      sorted_genotypes <- sort_genotypes(d$genotype)
      err_df <- compute_custom_errors(d, var, "genotype", input$error_bar_type, res$lsd, pooled_sem = NA)
      
      # Safe-merge letters to secure correct grouping alignment (prevents numeric sort errors)
      letters_df <- data.frame(
        genotype = as.character(sorted_genotypes),
        Letters = as.character(res$letters),
        stringsAsFactors = FALSE
      )
      err_df$genotype_char <- as.character(err_df$genotype)
      err_df <- merge(err_df, letters_df, by.x = "genotype_char", by.y = "genotype", all.x = TRUE)
      err_df$Treatment <- err_df$genotype
      
      if (input$ylim_zero) {
        y_min_val <- 0
      } else {
        y_min_val <- min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) * 0.95
        if (min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) >= 0) {
          y_min_val <- max(0, y_min_val)
        }
      }
      y_limit <- max(err_df$Mean + err_df$ErrLimit, na.rm = TRUE) * 1.15
      
      p <- ggplot(err_df, aes(x = Treatment, y = Mean, fill = Treatment)) +
        geom_bar(stat = "identity", width = 0.6, color = "black", show.legend = FALSE) +
        geom_errorbar(aes(ymin = Mean - ErrLimit, ymax = Mean + ErrLimit), width = 0.2, size = 0.7, color = "black") +
        geom_text(aes(label = Letters, y = Mean + ErrLimit), vjust = -0.5, size = 5, fontface = "bold") +
        scale_fill_manual(values = rep(bold_palette, length.out = nrow(err_df))) +
        labs(y = toupper(var), x = "Genotype") +
        coord_cartesian(ylim = c(y_min_val, y_limit)) +
        theme_classic(base_size = 14) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1, face="bold", color="black"), 
              axis.text.y = element_text(color="black", face="bold"),
              axis.title = element_text(face="bold"))
      return(p)
      
    } else {
      d <- standardize_2factor_names(d)
      var <- tolower(input$selected_plot_param)
      d[[var]] <- as.numeric(as.character(d[[var]]))
      
      main_is_col2_param <- if (design == "split_plot") (input$split_importance == "col3") else TRUE
      
      if (!"rep" %in% names(d) || all(is.na(d$rep))) {
        d$rep <- ave(1:nrow(d), d$factor_a, d$factor_b, FUN = seq_along)
      }
      
      res <- tryCatch({
        get_results_2factor_updated(d, var, design, main_is_col2_param)
      }, error = function(e) {
        list(
          vals_a = rep("", length(unique(d$factor_a))), sem_a = 0, lsd_val_a = 0, letters_a = rep("", length(unique(d$factor_a))),
          vals_b = rep("", length(unique(d$factor_b))), sem_b = 0, lsd_val_b = 0, letters_b = rep("", length(unique(d$factor_b))),
          comb_names = paste(d$factor_a, "x", d$factor_b), vals_ab = rep("", nrow(d)), sem_ab = 0, lsd_val_ab = 0,
          df_ab = 0, mse_ab = 0, levels_a = sort_genotypes(unique(d$factor_a)), levels_b = sort_genotypes(unique(d$factor_b))
        )
      })
      
      plot_type <- if (!is.null(input$two_factor_plot_type)) input$two_factor_plot_type else "fact_a"
      
      if (plot_type == "fact_a") {
        err_df <- compute_custom_errors(d, var, "factor_a", input$error_bar_type, res$lsd_val_a, pooled_sem = NA)
        
        # Safe-merge Factor A letters (Displays Duncan letters only, removing numeric mean strings)
        letters_df <- data.frame(
          factor_a = as.character(res$levels_a),
          Letters = as.character(res$letters_a),
          stringsAsFactors = FALSE
        )
        err_df$factor_a_char <- as.character(err_df$factor_a)
        err_df <- merge(err_df, letters_df, by.x = "factor_a_char", by.y = "factor_a", all.x = TRUE)
        err_df$Factor <- unname(err_df$factor_a)
        
        if (input$ylim_zero) {
          y_min_val <- 0
        } else {
          y_min_val <- min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) * 0.95
          if (min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) >= 0) {
            y_min_val <- max(0, y_min_val)
          }
        }
        y_limit <- max(err_df$Mean + err_df$ErrLimit, na.rm = TRUE) * 1.15
        
        p <- ggplot(err_df, aes(x = Factor, y = Mean, fill = Factor)) +
          geom_bar(stat = "identity", width = 0.5, color = "black", show.legend = FALSE) +
          geom_errorbar(aes(ymin = Mean - ErrLimit, ymax = Mean + ErrLimit), width = 0.2, size = 0.7) +
          geom_text(aes(label = Letters, y = Mean + ErrLimit), vjust = -0.5, size = 5, fontface="bold") +
          scale_fill_manual(values = rep(bold_palette, length.out = nrow(err_df))) +
          labs(x = "Factor A Levels", y = toupper(var)) +
          coord_cartesian(ylim = c(y_min_val, y_limit)) +
          theme_classic(base_size = 14) +
          theme(axis.text = element_text(color="black", face="bold"), axis.title = element_text(face="bold"))
        return(p)
        
      } else if (plot_type == "fact_b") {
        err_df <- compute_custom_errors(d, var, "factor_b", input$error_bar_type, res$lsd_val_b, pooled_sem = NA)
        
        # Safe-merge Factor B letters (Displays Duncan letters only, removing numeric mean strings)
        letters_df <- data.frame(
          factor_b = as.character(res$levels_b),
          Letters = as.character(res$letters_b),
          stringsAsFactors = FALSE
        )
        err_df$factor_b_char <- as.character(err_df$factor_b)
        err_df <- merge(err_df, letters_df, by.x = "factor_b_char", by.y = "factor_b", all.x = TRUE)
        err_df$Factor <- unname(err_df$factor_b)
        
        if (input$ylim_zero) {
          y_min_val <- 0
        } else {
          y_min_val <- min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) * 0.95
          if (min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) >= 0) {
            y_min_val <- max(0, y_min_val)
          }
        }
        y_limit <- max(err_df$Mean + err_df$ErrLimit, na.rm = TRUE) * 1.15
        
        p <- ggplot(err_df, aes(x = Factor, y = Mean, fill = Factor)) +
          geom_bar(stat = "identity", width = 0.5, color = "black", show.legend = FALSE) +
          geom_errorbar(aes(ymin = Mean - ErrLimit, ymax = Mean + ErrLimit), width = 0.2, size = 0.7) +
          geom_text(aes(label = Letters, y = Mean + ErrLimit), vjust = -0.5, size = 5, fontface="bold") +
          scale_fill_manual(values = rep(bold_palette, length.out = nrow(err_df))) +
          labs(x = "Factor B Levels", y = toupper(var)) +
          coord_cartesian(ylim = c(y_min_val, y_limit)) +
          theme_classic(base_size = 14) +
          theme(axis.text = element_text(color="black", face="bold"), axis.title = element_text(face="bold"))
        return(p)
        
      } else {
        d$interaction_col <- interaction(d$factor_a, d$factor_b, sep = " : ")
        
        if (is.na(res$df_ab) || res$df_ab <= 0 || is.na(res$mse_ab) || res$mse_ab == 0) {
          err_df <- compute_custom_errors(d, var, c("factor_a", "factor_b"), input$error_bar_type, lsd_val = 0, pooled_sem = 0)
          err_df$Letters <- ""
        } else {
          lsd_int <- LSD.test(d[[var]], d$interaction_col, res$df_ab, res$mse_ab, console = FALSE)
          grp_int <- lsd_int$groups
          grp_int$comb <- rownames(grp_int)
          
          parts <- strsplit(grp_int$comb, " : ")
          grp_int$factor_a <- sapply(parts, `[`, 1)
          grp_int$factor_b <- sapply(parts, `[`, 2)
          
          err_df <- compute_custom_errors(d, var, c("factor_a", "factor_b"), input$error_bar_type, res$lsd_val_ab, pooled_sem = NA)
          err_df <- merge(err_df, grp_int, by = c("factor_a", "factor_b"))
          err_df$Letters <- unname(as.character(err_df$groups))
        }
        
        if (input$ylim_zero) {
          y_min_val <- 0
        } else {
          y_min_val <- min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) * 0.95
          if (min(err_df$Mean - err_df$ErrLimit, na.rm = TRUE) >= 0) {
            y_min_val <- max(0, y_min_val)
          }
        }
        y_limit <- max(err_df$Mean + err_df$ErrLimit, na.rm = TRUE) * 1.15
        
        p <- ggplot(err_df, aes(x = factor_a, y = Mean, fill = factor_b)) +
          geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.75, color = "black") +
          geom_errorbar(aes(ymin = Mean - ErrLimit, ymax = Mean + ErrLimit), position = position_dodge(0.8), width = 0.25, size = 0.7) +
          geom_text(aes(label = Letters, y = Mean + ErrLimit), position = position_dodge(0.8), vjust = -0.5, size = 4.5, fontface="bold") +
          scale_fill_manual(values = bold_palette, name = "Factor B") +
          labs(x = "Factor A Levels", y = toupper(var)) +
          coord_cartesian(ylim = c(y_min_val, y_limit)) +
          theme_classic(base_size = 14) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "bold", color = "black"),
                axis.text.y = element_text(color="black", face="bold"), 
                axis.title = element_text(face="bold"))
        return(p)
      }
    }
  })
  
  make_bivariate_plot <- reactive({
    req(results$success, results$d1_raw, input$bivariate_x, input$bivariate_y)
    d <- results$d1_raw
    names(d) <- tolower(trimws(names(d)))
    x_var <- tolower(input$bivariate_x)
    y_var <- tolower(input$bivariate_y)
    
    plot_bivariate_relationship(d, x_var, y_var)
  })
  
  make_corr_plot <- reactive({
    req(results$success, results$d1_raw, input$corr_treatments_filter, input$corr_params_select)
    d <- results$d1_raw
    design <- results$design_used
    if (design %in% c("rcbd_1f", "crd_1f", "alpha_lattice")) {
      d <- standardize_names(d)
      trt_col <- "genotype"
    } else {
      d <- standardize_2factor_names(d)
      trt_col <- "factor_a"
    }
    
    d <- d[as.character(d[[trt_col]]) %in% input$corr_treatments_filter, ]
    
    params <- tolower(input$corr_params_select)
    req(length(params) >= 2)
    
    num_df <- d[, params, drop = FALSE]
    num_df <- as.data.frame(lapply(num_df, function(x) as.numeric(as.character(x))))
    
    valid_corr_cols <- sapply(num_df, function(col) {
      length(unique(col[!is.na(col)])) > 1
    })
    num_df <- num_df[, valid_corr_cols, drop = FALSE]
    req(ncol(num_df) >= 2)
    
    cor_mat <- cor(num_df, use = "pairwise.complete.obs")
    n <- ncol(num_df)
    p_mat <- matrix(NA, n, n)
    colnames(p_mat) <- colnames(cor_mat); rownames(p_mat) <- rownames(cor_mat)
    
    for (i in 1:n) {
      for (j in 1:n) {
        if (i == j) {
          p_mat[i, j] <- 0
        } else {
          p_val <- tryCatch({
            cor.test(num_df[[i]], num_df[[j]])$p.value
          }, error = function(e) {
            NA
          })
          p_mat[i, j] <- p_val
        }
      }
    }
    
    grid <- expand.grid(Var1 = colnames(cor_mat), Var2 = colnames(cor_mat))
    grid$Correlation <- sapply(1:nrow(grid), function(idx) cor_mat[grid$Var1[idx], grid$Var2[idx]])
    grid$Pvalue <- sapply(1:nrow(grid), function(idx) p_mat[grid$Var1[idx], grid$Var2[idx]])
    
    grid$Stars <- sapply(grid$Pvalue, function(p) {
      if (is.na(p)) return("")
      if (p < 0.001) return("***")
      if (p < 0.01) return("**")
      if (p < 0.05) return("*")
      return("")
    })
    
    grid$Label <- paste0(format(round(grid$Correlation, 2), nsmall = 2), grid$Stars)
    name_to_idx <- setNames(1:n, colnames(cor_mat))
    grid <- grid[name_to_idx[as.character(grid$Var1)] >= name_to_idx[as.character(grid$Var2)], ]
    
    dynamic_size <- max(2.2, min(4.5, 14 / n))
    
    p <- ggplot(grid, aes(x = Var1, y = Var2, fill = Correlation)) +
      geom_tile(color = "white", size = 0.5) +
      scale_fill_gradient2(low = "#f46d43", mid = "#ffffbf", high = "#66bd63", midpoint = 0, limit = c(-1,1)) +
      geom_text(aes(label = Label), color = "black", size = dynamic_size, fontface = "bold") +
      theme_minimal(base_size = 14) +
      theme(
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA),
        legend.background = element_rect(fill = "white", color = NA),
        axis.title = element_blank(),
        panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, face = "bold", color = "black"),
        axis.text.y = element_text(face = "bold", color = "black")
      )
    return(p)
  })
  
  output$bar_chart_output <- renderPlot({ make_bar_plot() })
  output$bivariate_relationship_output <- renderPlot({ make_bivariate_plot() })
  output$correlation_heatmap_output <- renderPlot({ make_corr_plot() })
  
  # Image File Download Handlers
  output$download_bar <- downloadHandler(
    filename = function() { paste0("BarPlot_", input$selected_plot_param, ".png") },
    content = function(file) { ggsave(file, plot = make_bar_plot(), device = "png", width = 8, height = 6, dpi = 300) }
  )
  
  output$download_bar_svg <- downloadHandler(
    filename = function() { paste0("BarPlot_", input$selected_plot_param, ".svg") },
    content = function(file) { ggsave(file, plot = make_bar_plot(), device = "svg", width = 8, height = 6) }
  )
  
  output$download_biv <- downloadHandler(
    filename = function() { paste0("Relationship_", input$bivariate_x, "_vs_", input$bivariate_y, ".png") },
    content = function(file) { ggsave(file, plot = make_bivariate_plot(), device = "png", width = 8, height = 6, dpi = 300) }
  )
  
  output$download_biv_svg <- downloadHandler(
    filename = function() { paste0("Relationship_", input$bivariate_x, "_vs_", input$bivariate_y, ".svg") },
    content = function(file) { ggsave(file, plot = make_bivariate_plot(), device = "svg", width = 8, height = 6) }
  )
  
  output$download_corr <- downloadHandler(
    filename = function() { "Correlation_Matrix_Heatmap.png" },
    content = function(file) { ggsave(file, plot = make_corr_plot(), device = "png", width = 8, height = 7, dpi = 300) }
  )
  
  output$download_corr_svg <- downloadHandler(
    filename = function() { "Correlation_Matrix_Heatmap.svg" },
    content = function(file) { ggsave(file, plot = make_corr_plot(), device = "svg", width = 8, height = 7) }
  )
  
  # Export PPTX Slide Handlers
  output$download_bar_pptx <- downloadHandler(
    filename = function() { paste0("BarPlot_", input$selected_plot_param, ".pptx") },
    content = function(file) {
      p <- make_bar_plot()
      tryCatch({
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        doc <- ph_with(doc, dml(ggobj = p), location = ph_location_fullsize())
        print(doc, target = file)
      }, error = function(e) {
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        tmp_img <- tempfile(fileext = ".png")
        ggsave(tmp_img, plot = p, width = 8, height = 6, dpi = 300)
        doc <- ph_with(doc, external_img(tmp_img), location = ph_location_fullsize())
        print(doc, target = file)
      })
    }
  )
  
  output$download_biv_pptx <- downloadHandler(
    filename = function() { paste0("Relationship_", input$bivariate_x, "_vs_", input$bivariate_y, ".pptx") },
    content = function(file) {
      p <- make_bivariate_plot()
      tryCatch({
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        doc <- ph_with(doc, dml(ggobj = p), location = ph_location_fullsize())
        print(doc, target = file)
      }, error = function(e) {
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        tmp_img <- tempfile(fileext = ".png")
        ggsave(tmp_img, plot = p, width = 8, height = 6, dpi = 300)
        doc <- ph_with(doc, external_img(tmp_img), location = ph_location_fullsize())
        print(doc, target = file)
      })
    }
  )
  
  output$download_corr_pptx <- downloadHandler(
    filename = function() { "Correlation_Heatmap.pptx" },
    content = function(file) {
      p <- make_corr_plot()
      tryCatch({
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        doc <- ph_with(doc, dml(ggobj = p), location = ph_location_fullsize())
        print(doc, target = file)
      }, error = function(e) {
        doc <- read_pptx()
        doc <- add_slide(doc, layout = "Blank", master = "Office Theme")
        tmp_img <- tempfile(fileext = ".png")
        ggsave(tmp_img, plot = p, width = 8, height = 7, dpi = 300)
        doc <- ph_with(doc, external_img(tmp_img), location = ph_location_fullsize())
        print(doc, target = file)
      })
    }
  )
}

# Run Shiny App
shinyApp(ui = ui, server = server)
