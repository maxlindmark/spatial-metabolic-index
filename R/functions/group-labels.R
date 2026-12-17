# Species and life stage labels for plots and tables, from the group column (e.g. "cod_adult")

group2_order <- c(
  "Cod Adult", "Cod Juvenile", "Flounder Adult", "Flounder Juvenile",
  "Plaice Adult", "Plaice Juvenile"
)

# Adds species and life_stage (title case, replacing any existing columns with these names) and group2 (e.g. "Cod Adult", a factor in the order above)
add_group2 <- function(df) {
  df |>
    dplyr::select(-dplyr::any_of(c("species", "life_stage"))) |>
    tidyr::separate(group, c("species", "life_stage"), sep = "_", remove = FALSE) |>
    dplyr::mutate(
      species = stringr::str_to_title(species),
      life_stage = stringr::str_to_title(life_stage),
      group2 = factor(paste(species, life_stage), levels = group2_order)
    )
}
