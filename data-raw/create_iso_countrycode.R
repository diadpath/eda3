# see DIADPATH_habitat data/iso_country.xlsx


countrycode <-   readxl::read_xlsx("data-raw/iso_countrycode.xlsx", sheet = "country")

usethis::use_data(countrycode, overwrite = TRUE)


