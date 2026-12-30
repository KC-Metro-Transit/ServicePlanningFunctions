#' Generate plot of year-over-year difference or percent change in ons by month between two years. Facet wrap by day type.
#'
#' @description Create plots of year-over-year difference or percent change in ons by month between two years from day type level aggregated data from get_monthly_ridership_fixed_rte().
#' Supports custom column legend grouping with 'group_level' parameter.
#'
#' @param dataframe Dataframe. Day type level aggregated data from get_monthly_ridership_fixed_rte().
#' @param select_year Numeric. Year. Typically later year.
#' @param base_year Numeric. Base year. Denominator for percent change.
#' @param route_filter Character. Filter 'route_name'. Can accept multiple values as a vector.
#' @param group_level Character. Grouping column for legend. Accepts 'route_name' and 'network' or user can create a custom column for legend and use column name here.
#' @param day_type Character. Day type. Weekday, Saturday, Sunday.
#' @param change_measure Character. Accepts either 'difference' or 'percent_change'. Calculates change from the month of the prior year.
#' @param return_type Character. Accepts either 'plt' or 'table'.
#' @param plt_label Character. Controls if plot should have labels. Accepts 'yes' or 'no'.
#' @param color_palette Character. A character string indicating the color map option to use. Nine options are available: "kcm", "magma", "inferno", "plasma",
#' "viridis", "cividis", "rocket" , "mako"  or "turbo" .
#' @param color_palette_direction Numeric. Sets the order of colors in the scale. If 1, the default,
#' colors are as output by viridis_pal. If -1, the order of colors is reversed. If the color_palette is "kcm", options are 0 - 4 and will control the order
#' of colors assigned to groups.
#' @returns ggplot2 plot of year-over-year difference or percent change in ons by month facetted by day type between two years from aggregated from get_monthly_ridership_fixed_rte().
#' Can produce tabular data if return_type = 'table'.
#'
#' @export

plot_monthly_yoy <- function(
  dataframe,
  select_year,
  base_year,
  route_filter,
  group_level = 'route_name',
  day_type = c('Weekday', 'Saturday', 'Sunday'),
  change_measure = 'difference',
  return_type = 'plt',
  plt_label = 'no',
  color_palette = "viridis",
  color_palette_direction = 1
) {
  data <- dataframe %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      day %in% day_type,
      route_name %in% route_filter,
      cal_year_num == select_year | cal_year_num == base_year
    )

  route_title <- paste0(sort(unique(data$route_name)), collapse = ", ")

  data <- data %>%
    dplyr::rename('group_level' = group_level) %>%
    dplyr::group_by(
      cal_year_num,
      year,
      cal_month_in_year_num,
      cal_month_short_name,
      day,
      group_level
    ) %>%
    dplyr::summarise(value = sum(avg_daily_ons))

  group_level_title <- dplyr::case_when(
    group_level == 'route_name' ~ 'Route',
    TRUE ~ group_level
  )

  data <- data %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      names = dplyr::case_when(
        year == select_year ~ 'post',
        year == base_year ~ 'before'
      )
    ) %>%
    dplyr::select(-c(year, cal_year_num)) %>%
    tidyr::pivot_wider(names_from = names, values_from = value) %>%
    dplyr::mutate(
      difference = post - before,
      #difference = value,
      per_change = difference / before,
      value = dplyr::case_when(
        change_measure == 'difference' ~ difference,
        change_measure == 'percent_change' ~ per_change
      )
    ) %>%
    dplyr::filter(!is.na(value)) %>%
    dplyr::mutate(
      value = dplyr::case_when(is.infinite(value) ~ 0, TRUE ~ value),
    )

  plt <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = cal_month_short_name, y = value, fill = group_level)
  ) +
    #ggplot2::geom_col(position = ggplot2::position_stack()) +
    ggplot2::scale_x_discrete(
      labels = scales::label_wrap(10),
      guide = guide_axis(angle = 45)
    ) +
    ggplot2::labs(
      caption = stringr::str_wrap(
        paste(
          "Route(s):",
          route_title,
          sep = " "
        )
      )
    )

  if (change_measure == 'difference') {
    plt_title <- paste0(
      ' Change in Average Daily Ons, ',
      base_year,
      ' & ',
      select_year
    )

    plt <- plt +
      ggplot2::geom_col(position = ggplot2::position_stack()) +
      ggplot2::ggtitle(plt_title) +
      ggplot2::facet_wrap(~day) +
      ServicePlanningFunctions::style_kcm()

    if (plt_label == 'yes') {
      plt <- plt +
        ggplot2::geom_label(
          aes(
            label = scales::comma(round(value)),
            group = factor(group_level)
          ),
          fill = "white",
          color = 'black',
          position = ggplot2::position_stack(.9),
          vjust = 1
        )
    }
  }

  if (change_measure == 'percent_change') {
    plt_title <- paste0(
      ' Percent Change in Average Daily Ons, ',
      base_year,
      ' & ',
      select_year
    )

    plt <- plt +
      ggplot2::geom_col(position = ggplot2::position_dodge()) +
      ggplot2::ggtitle(plt_title) +
      ggplot2::scale_y_continuous(labels = scales::percent) +
      ggplot2::facet_wrap(~day) +
      ServicePlanningFunctions::style_kcm()

    if (plt_label == 'yes') {
      plt <- plt +
        geom_label(
          aes(
            label = scales::percent(round(value, digits = 2), accuracy = 1),
            group = factor(group_level)
          ),
          fill = "white",
          color = 'black',
          position = ggplot2::position_dodge(.9),
          vjust = 1
        )
    }
  }

  if (return_type == 'table') {
    data_table <- data %>%
      ungroup() %>%
      mutate(value = round(value, digits = 0))
  } else if (return_type == "plt") {
    if (color_palette == "kcm") {
      plt <- plt +
        ServicePlanningFunctions::style_kcm_colors_default(
          color_palette_direction = color_palette_direction
        ) +
        ggplot2::scale_y_continuous(labels = scales::label_comma())
      plt
    } else {
      plt <- plt +
        viridis::scale_fill_viridis(
          discrete = TRUE,
          name = 'Legend',
          option = color_palette,
          direction = color_palette_direction
        ) +
        ggplot2::scale_y_continuous(labels = scales::label_comma())
      plt
    }
  }
}
