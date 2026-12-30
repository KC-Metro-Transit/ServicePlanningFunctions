#' Get Monthly Ridership Fixed Route from T-BIRD
#' @description Export month level ons and trips by period from DP.MONTHLY_RIDERSHIP_FIXED_RTE. Note that day_part_cd on weekends has 3 periods from 2016 - 2021: DAY, XEV, and XNT
#'
#' @param cal_year_num Interger. Year. Can accept multiple values as a vector.
#' @param route Numeric. The route identifiers of interest. Values to be treated as characters to allow for non-numeric route identifiers. Can accept multiple values as a vector.
#' @param sched_day_type_coded_num Numeric. Day of the week. 0 - Weekday, 1 - Saturday, 2 - Sunday.
#' @param tbird_connection The connection object created by connect_to_tbird()
#'
#' @returns Dataframe of ons and trips from DP.MONTHLY_RIDERSHIP_FIXED_RTE.
#'
#' @export
#'
get_monthly_ridership_fixed_rte <- function(
  cal_year_num,
  route,
  sched_day_type_coded_num = c(0, 1, 2),
  tbird_connection
) {
  DBI::dbGetQuery(
    tbird_connection,
    glue::glue_sql(
      "
SELECT [CAL_YEAR_NUM]
      ,[CAL_MONTH_IN_YEAR_NUM]
      ,[CAL_MONTH_SHORT_NAME]
      ,[SCHED_DAY_TYPE_CODED_NUM]
      ,[DAYS_IN_MONTH_CNT]
      ,[SERVICE_RTE_NUM] as route
      ,[NTD_MODE]
      ,[INBD_OUTBD_CD]
      ,[DAY_PART_CD]
      ,[DAILY_TRIP_CNT]
      ,[PSNGR_BOARDINGS]
      ,[PSNGR_MILES]
      ,[PSNGR_BOARDINGS_AVG_PER_DAY] 
      ,[PSNGR_MILES_AVG_PER_DAY]
  FROM [DP].[MONTHLY_RIDERSHIP_FIXED_RTE]
  WHERE [CAL_YEAR_NUM] IN ({vals1*})
  AND SERVICE_RTE_NUM IN ({vals2*})
  AND SCHED_DAY_TYPE_CODED_NUM IN ({vals3*})
  AND [DAY_PART_CD] IS NOT NULL
  ",
      vals1 = cal_year_num,
      vals2 = route,
      vals3 = sched_day_type_coded_num,
      .con = tbird_connection
    )
  ) %>%
    janitor::clean_names() %>%
    dplyr::mutate(
      # Note that weekend periods from 2016 - 2021 have 3 periods (Day, Evening, Night) rather than 5
      period = factor(
        dplyr::case_when(
          day_part_cd == 'AM' ~ 'AM Peak',
          day_part_cd == 'MID' ~ 'Midday',
          day_part_cd == 'PM' ~ 'PM Peak',
          day_part_cd == 'XEV' ~ 'Evening',
          day_part_cd == 'XNT' ~ 'Night',
          day_part_cd == 'DAY' ~ 'Day'
        ),
        levels = c("AM Peak", "Midday", "PM Peak", 'Day', 'Evening', 'Night')
      ),
      day = dplyr::case_when(
        sched_day_type_coded_num == 0 ~ 'Weekday',
        sched_day_type_coded_num == 1 ~ 'Saturday',
        sched_day_type_coded_num == 2 ~ 'Sunday'
      ),
      day = factor(day, levels = c("Weekday", "Saturday", "Sunday")),
      cal_month_short_name = fct_reorder(
        cal_month_short_name,
        cal_month_in_year_num
      ),
      year = as.character(cal_year_num),
      year = fct_reorder(
        year,
        cal_year_num
      )
    ) %>%
    ServicePlanningFunctions::clean_service_rte_name(as.character(route)) %>%
    dplyr::rename(route_name = clean_route)
}
