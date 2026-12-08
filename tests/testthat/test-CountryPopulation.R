test_that("CountryPopulation rejects an unknown country", {
  expect_error(
    CountryPopulation("Atlantis"),
    "Country name was not found in WorldPopulation"
  )
})
