## Defines function "agg_county" for aggregating spending data by county ##
agg_county <- function(df){
  df <- df |>
    group_by(recipient_county_name) |>
    summarize(spending = sum(spending))
  df
}