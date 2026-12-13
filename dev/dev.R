pkgdown::build_articles(pkg = ".")

usethis::use_vignette("rivers", "Rivers")  # an extra article
usethis::use_vignette("electrofishing", "Electrofishing")

# test pkdown

yaml::read_yaml("_pkgdown.yml")
pkgdown::check_pkgdown()
pkgdown::build_site()
