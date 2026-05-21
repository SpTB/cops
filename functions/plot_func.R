day_plot <- function(data, var) {
  var_name <- as_name(enquo(var))
  
  xt <- data %>%
    pivot_wider(
      id_cols = c(date, monkey),
      names_from = stat,
      values_from = all_of(var_name)
    )
  
  ggplot(
    xt,
    aes(x = date, y = .data[["mean"]],
        color = monkey, fill = monkey)
  ) +
    geom_ribbon(
      aes(
        ymin = .data[["mean"]] - 2 * .data[["se"]],
        ymax = .data[["mean"]] + 2 * .data[["se"]]
      ),
      alpha = 0.2,
      color = NA
    ) +
    geom_line(linewidth=1.15) +
    geom_point(size=4)+
    theme_classic() +
    theme(
      axis.text=element_text(size=13),
      axis.title=element_text(size=15),
      legend.text = element_text(size=12))+
    labs(y = var_name)
}
trial_plot<- function(data, var, group, group2 = NULL, col = NULL) {
  group_quo  <- enquo(group)
  group2_quo <- enquo(group2)
  
  three_shade_palette <- function(col, levels, level_name) {
    palettes <- list(
      red = list(
        `3` = c("#f4a3a3", "#d62728", "#7f0000"),
        `5` = c("#fee0d2", "#fcae91", "#d62728", "#a50f15", "#67000d")
      ),
      blue = list(
        `3` = c("#9ecae1", "#1f77b4", "#08306b"),
        `5` = c("#deebf7", "#9ecae1", "#1f77b4", "#08519c", "#08306b")
      ),
      green = list(
        `3` = c("#a1d99b", "#2ca02c", "#005a32"),
        `5` = c("#e5f5e0", "#a1d99b", "#2ca02c", "#238b45", "#005a32")
      )
    )
    
    if (!is.character(col) || length(col) != 1L || is.na(col)) {
      stop("`col` must be one of 'red', 'blue', or 'green'.", call. = FALSE)
    }
    
    col <- tolower(col)
    
    if (!(col %in% names(palettes))) {
      stop("`col` must be one of 'red', 'blue', or 'green'.", call. = FALSE)
    }
    
    n_levels <- as.character(length(levels))
    
    if (!(n_levels %in% names(palettes[[col]]))) {
      stop(
        sprintf(
          "`col` currently supports exactly 3 or 5 %s levels; got %d.",
          level_name,
          length(levels)
        ),
        call. = FALSE
      )
    }
    
    stats::setNames(palettes[[col]][[n_levels]], levels)
  }
  
  if (quo_is_null(group2_quo)) {
    tab <- data %>%
      group_by(!!group_quo) %>%
      summarise(
        m  = mean({{ var }}, na.rm = TRUE),
        sd = sd({{ var }}, na.rm = TRUE),
        se = sd / sqrt(n()),
        n  = n(),
        .groups = "drop"
      ) %>%
      mutate(label = paste0(as.character(!!group_quo), " (n=", n, ")"))
    
    if (is.null(col)) {
      p <- ggplot(tab, aes(x = !!group_quo, y = m))
    } else {
      group_name <- as_name(group_quo)
      group_levels <- if (is.factor(tab[[group_name]])) {
        levels(droplevels(tab[[group_name]]))
      } else {
        sort(unique(as.character(tab[[group_name]])))
      }
      pal <- three_shade_palette(col, group_levels, group_name)
      
      tab <- tab %>%
        mutate(.plot_col = as.character(!!group_quo))
      
      p <- ggplot(tab, aes(x = !!group_quo, y = m, color = .data[[".plot_col"]])) +
        scale_color_manual(values = pal, guide = "none")
    }
    
    p +
      geom_pointrange(aes(
        ymin = m - 2 * se,
        ymax = m + 2 * se
      ), size=prs, linewidth=lw) +
      scale_x_discrete(labels = setNames(tab$label, tab[[as_name(group_quo)]])) +
      theme_classic() +
      theme(
        axis.text=element_text(size=txt_ax),
        axis.title=element_text(size=txt_axtit),
        legend.text = element_text(size=txt_leg))+
      labs(
        x = as_label(group_quo),
        y = as_label(enquo(var))
      )
    
  } else {
    g1_name <- as_name(group_quo)
    g2_name <- as_name(group2_quo)
    
    tab <- data %>%
      group_by(!!group_quo, !!group2_quo) %>%
      summarise(
        m  = mean({{ var }}, na.rm = TRUE),
        sd = sd({{ var }}, na.rm = TRUE),
        se = sd / sqrt(n()),
        n  = n(),
        .groups = "drop"
      ) %>%
      mutate(cell = interaction(!!group_quo, !!group2_quo, sep = " × ", drop = TRUE))
    
    lab_df <- data %>%
      count(!!group_quo, !!group2_quo, name = "n") %>%
      mutate(
        cell = interaction(!!group_quo, !!group2_quo, sep = " × ", drop = TRUE),
        label = paste0(.data[[g1_name]], " × ", .data[[g2_name]], " (n=", n, ")")
      )
    
    g1_levels <- lab_df %>%
      distinct(!!group_quo) %>%
      pull(!!group_quo) %>%
      as.character()
    
    g2_levels <- lab_df %>%
      distinct(!!group2_quo) %>%
      pull(!!group2_quo) %>%
      as.character()
    
    # one color per second-group level, repeated across first-group levels
    if (is.null(col)) {
      pal <- setNames(scales::hue_pal()(length(g2_levels)), g2_levels)
    } else {
      pal <- three_shade_palette(col, g2_levels, g2_name)
    }
    
    cell_order <- unlist(lapply(g2_levels, function(g2) {
      paste(g1_levels, g2, sep = " × ")
    }))
    
    values <- setNames(
      unlist(lapply(g2_levels, function(g2) rep(pal[[g2]], length(g1_levels)))),
      cell_order
    )
    
    labels_vec <- setNames(lab_df$label, as.character(lab_df$cell))
    
    ggplot(tab, aes(x = !!group_quo, y = m, color = cell, group = cell)) +
      geom_pointrange(
        aes(
          ymin = m - 2 * se,
          ymax = m + 2 * se
        ),
        position = position_dodge(width = 0.3),
        size=prs, linewidth=lw
      ) +
      scale_color_manual(
        values = values,
        breaks = names(labels_vec),
        labels = labels_vec
      ) +
      theme_classic()+
      theme(
        axis.text=element_text(size=txt_ax),
        axis.title=element_text(size=txt_axtit),
        legend.text = element_text(size=txt_leg)) +
      labs(
        x = as_label(group_quo),
        y = as_label(enquo(var)),
        color = paste(as_label(group_quo), "×", as_label(group2_quo))
      )
  }
}

pool_plot <- function(summary_data, var, group, group2 = NULL, keep_fct_labels = FALSE, col = NULL) {
  group_quo <- rlang::enquo(group)
  group2_quo <- rlang::enquo(group2)
  var_name <- rlang::as_name(rlang::enquo(var))
  
  tab0 <- dplyr::filter(summary_data, .data$variable == var_name)
  
  three_shade_palette <- function(col, levels, level_name) {
    palettes <- list(
      red = list(
        `3` = c("#f4a3a3", "#d62728", "#7f0000"),
        `5` = c("#fee0d2", "#fcae91", "#d62728", "#a50f15", "#67000d")
      ),
      blue = list(
        `3` = c("#9ecae1", "#1f77b4", "#08306b"),
        `5` = c("#deebf7", "#9ecae1", "#1f77b4", "#08519c", "#08306b")
      ),
      green = list(
        `3` = c("#a1d99b", "#2ca02c", "#005a32"),
        `5` = c("#e5f5e0", "#a1d99b", "#2ca02c", "#238b45", "#005a32")
      )
    )
    
    if (!is.character(col) || length(col) != 1L || is.na(col)) {
      stop("`col` must be one of 'red', 'blue', or 'green'.", call. = FALSE)
    }
    
    col <- tolower(col)
    
    if (!(col %in% names(palettes))) {
      stop("`col` must be one of 'red', 'blue', or 'green'.", call. = FALSE)
    }
    
    n_levels <- as.character(length(levels))
    
    if (!(n_levels %in% names(palettes[[col]]))) {
      stop(
        sprintf(
          "`col` currently supports exactly 3 or 5 %s levels; got %d.",
          level_name,
          length(levels)
        ),
        call. = FALSE
      )
    }
    
    stats::setNames(palettes[[col]][[n_levels]], levels)
  }
  
  if (rlang::quo_is_null(group2_quo)) {
    tab <- tab0 %>%
      dplyr::mutate(label = paste0(as.character(!!group_quo), " (n=", .data$n, ")"))
    
    if (is.null(col)) {
      p <- ggplot2::ggplot(tab, ggplot2::aes(x = !!group_quo, y = .data$mean))
    } else {
      group_name <- rlang::as_name(group_quo)
      group_levels <- if (keep_fct_labels && is.factor(tab[[group_name]])) {
        levels(droplevels(tab[[group_name]]))
      } else {
        sort(unique(as.character(tab[[group_name]])))
      }
      pal <- three_shade_palette(col, group_levels, group_name)
      
      tab <- tab %>%
        dplyr::mutate(.plot_col = as.character(!!group_quo))
      
      p <- ggplot2::ggplot(tab, ggplot2::aes(x = !!group_quo, y = .data$mean, color = .data[[".plot_col"]])) +
        ggplot2::scale_color_manual(values = pal, guide = "none")
    }
    
    p +
      ggplot2::geom_pointrange(
        ggplot2::aes(
          ymin = .data$mean - 2 * .data$se,
          ymax = .data$mean + 2 * .data$se
        ),
        size = prs, linewidth = lw
      ) +
      ggplot2::scale_x_discrete(labels = stats::setNames(tab$label, tab[[rlang::as_name(group_quo)]])) +
      ggplot2::theme_classic() +
      ggplot2::theme(
        axis.text = ggplot2::element_text(size = txt_ax),
        axis.title = ggplot2::element_text(size = txt_axtit),
        legend.text = ggplot2::element_text(size = txt_leg)
      ) +
      ggplot2::labs(
        x = rlang::as_label(group_quo),
        y = var_name
      )
  } else {
    g1_name <- rlang::as_name(group_quo)
    g2_name <- rlang::as_name(group2_quo)
    
    tab <- tab0 %>%
      dplyr::mutate(cell = interaction(!!group_quo, !!group2_quo, sep = " × ", drop = TRUE))
    
    lab_df <- tab %>%
      dplyr::mutate(
        cell = interaction(!!group_quo, !!group2_quo, sep = " × ", drop = TRUE),
        label = paste0(.data[[g1_name]], " × ", .data[[g2_name]], " (n=", .data$n, ")")
      )
    
    # g1_levels <- lab_df %>%
    #   dplyr::distinct(!!group_quo) %>%
    #   dplyr::pull(!!group_quo) %>%
    #   as.character()
    # 
    # g2_levels <- lab_df %>%
    #   dplyr::distinct(!!group2_quo) %>%
    #   dplyr::pull(!!group2_quo) %>%
    #   as.character()
    if (keep_fct_labels) {
      get_plot_levels <- function(x) {
        if (is.factor(x)) {
          levels(droplevels(x))
        } else {
          unique(as.character(x))
        }
      }
      
      g1_levels <- get_plot_levels(lab_df[[g1_name]])
      g2_levels <- get_plot_levels(lab_df[[g2_name]])
    } else {
      g1_levels <- sort(unique(as.character(lab_df[[g1_name]])))
      g2_levels <- sort(unique(as.character(lab_df[[g2_name]])))
    }
    
    if (is.null(col)) {
      pal <- stats::setNames(scales::hue_pal()(length(g2_levels)), g2_levels)
    } else {
      pal <- three_shade_palette(col, g2_levels, g2_name)
    }
    
    cell_order <- unlist(lapply(g2_levels, function(g2) {
      paste(g1_levels, g2, sep = " × ")
    }))
    
    values <- stats::setNames(
      unlist(lapply(g2_levels, function(g2) rep(pal[[g2]], length(g1_levels)))),
      cell_order
    )
    
    labels_vec <- stats::setNames(lab_df$label, as.character(lab_df$cell))
    cell_breaks <- cell_order[cell_order %in% unique(as.character(tab$cell))]
    labels_vec <- labels_vec[cell_breaks]
    
    ggplot2::ggplot(tab, ggplot2::aes(x = !!group_quo, y = .data$mean, color = .data$cell, group = .data$cell)) +
      ggplot2::geom_pointrange(
        ggplot2::aes(
          ymin = .data$mean - 2 * .data$se,
          ymax = .data$mean + 2 * .data$se
        ),
        position = ggplot2::position_dodge(width = 0.3),
        size = prs, linewidth = lw
      ) +
      ggplot2::scale_color_manual(
        values = values,
        breaks = cell_breaks,
        labels = labels_vec
      ) +
      ggplot2::theme_classic() +
      ggplot2::theme(
        axis.text = ggplot2::element_text(size = txt_ax),
        axis.title = ggplot2::element_text(size = txt_axtit),
        legend.text = ggplot2::element_text(size = txt_leg)
      ) +
      ggplot2::labs(
        x = rlang::as_label(group_quo),
        y = var_name,
        color = paste(rlang::as_label(group_quo), "×", rlang::as_label(group2_quo))
      )
  }
}
