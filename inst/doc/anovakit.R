## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6,
                      fig.height = 3.5, dpi = 96)
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(x, format = "f", digits = 3)

## ----install, eval = FALSE----------------------------------------------------
# # install.packages("remotes")
# remotes::install_github("elkronos/anovakit", build_vignettes = TRUE)

## ----library------------------------------------------------------------------
library(anovakit)

## ----data---------------------------------------------------------------------
table(mtcars$cyl)
round(tapply(mtcars$mpg, mtcars$cyl, sd), 2)

## ----welch--------------------------------------------------------------------
fit <- anova_welch(mtcars, "mpg", "cyl")
fit

## ----welch-notes--------------------------------------------------------------
fit$notes

## ----welch-summary------------------------------------------------------------
summary(fit)

## ----welch-tables-------------------------------------------------------------
fit$posthoc[, c("group1", "group2", "difference", "conf_low", "conf_high",
                "p_adjusted")]

## ----welch-plot---------------------------------------------------------------
plot(fit, "means")

## ----ancova-------------------------------------------------------------------
anc <- anova_ancova(mtcars, "mpg", "cyl", "wt")
anc

## ----ancova-numbers, include = FALSE------------------------------------------
wt_means <- tapply(mtcars$wt, mtcars$cyl, mean)
wt_sd <- sqrt(sum(tapply(mtcars$wt, mtcars$cyl,
                         function(v) sum((v - mean(v))^2))) / (nrow(mtcars) - 3))
wt_gap <- diff(range(wt_means)) / wt_sd
wt_max4 <- max(mtcars$wt[mtcars$cyl == 4])
wt_min8 <- min(mtcars$wt[mtcars$cyl == 8])

## ----ancova-tables------------------------------------------------------------
anc$emmeans
anc$posthoc[, c("contrast", "estimate", "conf_low", "conf_high",
                "p_adjusted")]

## ----ancova-plot, fig.width = 8, fig.height = 4.5-----------------------------
plot(anc, "covariate")

