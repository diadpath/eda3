#' Helper function to calculate various model and summarize results
#'
#' @param var The list of variables for which we will test concurrent models
#' @param originform The main formula to which var will be appended
#' @param modeltype Either delta or gamma
#' @param... other arguments passed to gam
fnmodel <- function(var, originform, modeltype, .data, ...) {
  # initial checks
  if (length(modeltype) != 1) stop("modeltype should be of length 1")
  if (!modeltype %in% c("glmbinomial", "glmgamma", "gamdelta", "gamgamma", "bamdelta", "bamgamma", "glmm_lmer")) {
    stop(
      "modeltype should be 'glmbinomial' or 'glmgamma' or 'gamdelta' or 'gamgamma' or 'bamdelta' or 'bamgamma' or 'glmm_lmer' or check yourself in code"
    )
  }
  if (!class(originform) == "character") stop("originform must be of class character")
  if (!class(var) == "character") stop("var form must be of class character")
  if (!"purrr" %in% (.packages())) stop("you should load the purrr package to use this function")
  if (!"broom" %in% (.packages())) stop("you should load the broom package to use this function")
  # main purrr

  if (modeltype != "glmm_lmer") { # glance() not working for glmer()
    result <- tibble("vartested" = var)
    result <- result %>%
      mutate(formula = purrr::map_chr(result$vartested, .f = .fnformula)) %>%
      mutate(mymodel = purrr::map(formula, ~ possibly(.fnmymodel(modeltype. = modeltype), otherwise = "error", quiet = FALSE)(.x))) %>%
      mutate(ismodel = purrr::map_lgl(mymodel, ~ !is.character(.x)))
    finalresult <- bind_rows(
      result %>% filter(ismodel) %>%
        mutate(
          gla = mymodel %>% purrr::map(glance),
          tid = mymodel %>% purrr::map(tidy),
          # aug = mymodel %>% purrr::map(augment),
          AIC = mymodel %>% purrr::map_dbl(.fnAIC)
        ),
      result %>% filter(!ismodel) %>%
        mutate(
          gla = as.list(NA),
          tid = as.list(NA),
          # aug = NA,
          AIC = as.numeric(NA)
        )
    )
  }
  cat("END OF THE TASK ! \n")
  return(finalresult)
}


#' Internal functions
#' paste main formula from originform and otherformulas
#' @noRd
.fnformula <- function(var,form=originform){
  form <- gsub("\\n", "", form)
  form <- gsub("\\t", "", form)
  paste0(form, var)
}


#' change character to formula and apply gam
#' @noRd
.fnmymodel <- function(textformula, modeltype., ...) {

  .formula <- as.formula(textformula)
  if (modeltype. == "gamdelta") {
    cat("Running model for ", textformula, "\n")
    gg <- gam(.formula, data = .data, family = binomial, ...)
  } else if (modeltype. == "gamgamma") {
    cat("Running model for ", textformula, "\n")
    # browser() to see why a model is not running
    gg <- gam(.formula, data = .data, family = Gamma(link = log), ...)
  } else if (modeltype. == "bamdelta") {
    cat("Running bam model for ", textformula, "\n")
    gg <- bam(.formula, data = .data, family = binomial, ...)
  } else if (modeltype. == "bamgamma") {
    cat("Running model for ", textformula, "\n")
    # browser() to see why a model is not running
    gg <- bam(.formula, data = .data, family = Gamma(link = log), ...)
  } else if (modeltype. == "glmbinomial") {
    cat("Running model for ", textformula, "\n")
    # browser() to see why a model is not running
    gg <- glm(.formula, data = .data, family = binomial, ...)
  } else if (modeltype. == "glmgamma") {
    # browser()
    gg <- glm(.formula, data = .data, family = Gamma(link = log), ...)
    cat("Running model for ", textformula, "\n")
  } else if (modeltype. == "glmm_lmer") {
    cat("Running model for ", textformula, "\n")
    # browser() #to see why a model is not running
    gg <- glmer(.formula, data = .data, family = Gamma(link = log), ...)
  } else {
    stop("wrong modeltype")
  }

  return(gg)
}

#' R²c represents the proportion of variance explained by fixed effects and random effects in mixted model
#' R²m epresents the proportion of variance explained by fixed effects ignoring random effects
#' The model having familty  Gamma(link=log), the lognormal r2 is more appropriate.
#' @noRd
.fnR2 <- function(.x){
  r.squaredGLMM(.x)["lognormal","R2c"]
}


# Using "AIC" does not work, I don't know why but I have to build a function....
#' @noRd
.fnAIC <- function(.x){
  AIC(.x)
}
