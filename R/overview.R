data_overview <- function(panel, catalog) {
  summarise_coverage(panel) |>
    left_join(catalog, by = c("variable" = "label")) |>
    transmute(
      Variable = variable,
      Group = group,
      Unit = unname(unit_labels[unit]),
      `Unit confirmed` = ifelse(unit_confirmed, "yes", "no"),
      Observations = n_obs,
      First = format(first_obs, "%Y-%m"),
      Last = format(last_obs, "%Y-%m")
    )
}
