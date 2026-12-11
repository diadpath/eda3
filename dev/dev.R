pkgdown::build_articles(pkg = ".")
pkgdown::build_site()
usethis::use_vignette("rivers", "Rivers")  # an extra article
usethis::use_vignette("electrofishing", "Electrofishing")

# test pkdown

yaml::read_yaml("_pkgdown.yml")
pkgdown::check_pkgdown()
