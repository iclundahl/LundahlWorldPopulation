#' Plot population estimates for a country or area
#'
#' Draws a line graph of annual population estimates from 1950 to 2020.
#'
#' @param country_name A country or area name as listed in WorldPopulation.
#' @return A ggplot object showing population in thousands by year.
#' @export
CountryPopulation <- function(country_name) {
  population_data <- LundahlWorldPopulation::WorldPopulation

  if (!(country_name %in% population_data$Country)) {
    stop("Country name was not found in WorldPopulation.")
  }

  country_data <- dplyr::filter(population_data, Country == country_name)

  ggplot2::ggplot(country_data, ggplot2::aes(x = Year, y = Population)) +
    ggplot2::geom_line() +
    ggplot2::labs(
      x = "Year",
      y = "Population (thousands)",
      title = country_name
    ) +
    ggplot2::theme_bw()
}
