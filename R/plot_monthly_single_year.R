#' Generate plot of ons by month for a single year. Facet wrap by day type.
#'
#' @description Create plots of ons for a single day type facetted by year from day type level aggregated data from get_monthly_ridership_fixed_rte().
#'  Supports custom column legend grouping with 'group_level' parameter.
#'
#' @param dataframe Dataframe. Day type level aggregated data from get_monthly_ridership_fixed_rte().
#' @param select_year Numeric. Year.
#' @param route_filter Character. Filter 'route_name'. Can accept multiple values as a vector.
#' @param group_level Character. Grouping column for legend. Accepts 'route_name' and 'network' or user can create a custom column for legend and use column name here.
#' @param day_type Character. Day type. Weekday, Saturday, Sunday.
#' @param return_type Character. Accepts either 'plt' or 'table'.
#' @param plt_label Character. Controls if plot should have labels. Accepts 'yes' or 'no'.
#' @param color_palette Character. A character string indicating the color map option to use. Nine options are available: "kcm", "magma", "inferno", "plasma",
#' "viridis", "cividis", "rocket" , "mako"  or "turbo" .
#' @param color_palette_direction Numeric. Sets the order of colors in the scale. If 1, the default,
#' colors are as output by viridis_pal. If -1, the order of colors is reversed. If the color_palette is "kcm", options are 0 - 4 and will control the order
#' of colors assigned to groups.
#' @returns ggplot2 plot of ons by month facetted by day type for a single year from aggregated from get_monthly_ridership_fixed_rte(). Can produce tabular data if return_type = 'table'.
#'
#' @export

plot_monthly_single_year <- function(
  dataframe,
  select_year,
  route_filter,
  group_level = 'route_name',
  day_type = c('Weekday', 'Saturday', 'Sunday'),
  return_type = 'plt',
  plt_label = 'no',
  color_palette = "viridis",
  color_palette_direction = 1
) {
  data <- dataframe %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      cal_year_num == select_year,
      day %in% day_type,
      route_name %in% route_filter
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

  plt_title <- paste0('Average Daily Ons, ', select_year)

  plt <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = cal_month_short_name, y = value, fill = group_level)
  ) +
    ggplot2::geom_col(position = position_stack()) +
    ggplot2::ggtitle(plt_title) +
    ggplot2::scale_x_discrete(
      labels = scales::label_wrap(10),
      guide = guide_axis(angle = 45)
    ) +
    ggplot2::facet_wrap(~day) +
    ServicePlanningFunctions::style_kcm() +
    ggplot2::labs(
      caption = stringr::str_wrap(
        paste(
          "Route(s):",
          route_title,
          sep = " "
        )
      )
    )

  if (plt_label == 'yes') {
    plt <- plt +
      ggplot2::geom_label(
        ggplot2::aes(
          label = scales::comma(round(value)),
          group = factor(group_level)
        ),
        fill = "white",
        color = 'black',
        position = ggplot2::position_stack(.9),
        vjust = 1
      )
  }

  if (return_type == 'table') {
    data_table <- data %>%
      dplyr::ungroup() %>%
      dplyr::mutate(value = round(value, digits = 0)) %>%
      tidyr::pivot_wider(names_from = day, values_from = value)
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
