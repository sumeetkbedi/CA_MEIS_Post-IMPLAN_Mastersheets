## Defines function "agg_district" for aggregating spending data by district ##
agg_district <- function(df){
  df <- df |>
    group_by(recipient_congressional_district) |>
    summarize(spending = sum(spending))
  df
}