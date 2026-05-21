pivot_dist <- function(data, base_var) {
  base_name <- as_name(enquo(base_var))
  
  cols <- paste0(base_name, c("Far", "Mid", "Near"))
  
  data %>%
    pivot_longer(
      cols = all_of(cols),
      names_to = "tracked_dist_name",
      values_to = "tracked_dist_val"
    ) %>%
    mutate(
      tracked_dist_name = recode(tracked_dist_name,
                                 !!cols[1] := "far",
                                 !!cols[2] := "mid",
                                 !!cols[3] := "near"
      )
    )
}

pivot_dist2 <- function(data, base_var, count_base = "nTrackedSamples") {
  base_name <- rlang::as_name(rlang::enquo(base_var))
  
  dplyr::bind_rows(
    data %>%
      dplyr::mutate(
        tracked_dist_name = "far",
        !!base_name := .data[[paste0(base_name, "Far")]],
        !!count_base := .data[[paste0(count_base, "Far")]]
      ),
    data %>%
      dplyr::mutate(
        tracked_dist_name = "mid",
        !!base_name := .data[[paste0(base_name, "Mid")]],
        !!count_base := .data[[paste0(count_base, "Mid")]]
      ),
    data %>%
      dplyr::mutate(
        tracked_dist_name = "near",
        !!base_name := .data[[paste0(base_name, "Near")]],
        !!count_base := .data[[paste0(count_base, "Near")]]
      )
  )
}