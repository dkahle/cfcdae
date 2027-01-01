library(cfcdae)

# Regression for #4 (assisted by OpenAI Codex).
# D deliberately collides with stats::D; fit data are not attached.
local({
    old <- options(contrasts = c("contr.sum", "contr.poly"))
    on.exit(options(old))

    d <- transform(lme4::sleepstudy, D = factor(Days))
    d$Reaction[11L] <- NA_real_
    fit <- nlme::lme(Reaction ~ D, random = ~ 1 | Subject, data = d,
                     subset = Days %in% c(0, 3, 6, 9), na.action = na.omit)
    levels <- c("0", "3", "6", "9")
    new <- data.frame(D = factor(levels, levels = levels))
    C <- c(-1, 0, 0, 1)
    # Independent fixed-effect linear-prediction oracle.
    X <- model.matrix(~ D, new, contrasts.arg = list(D = "contr.sum"))
    means <- as.numeric(X %*% nlme::fixef(fit))
    L <- drop(crossprod(C, X))
    expected <- c(sum(C * means), sqrt(drop(L %*% vcov(fit) %*% L)))

    check <- function(m) {
        out <- linear.contrast(m, D, C)
        stopifnot(isTRUE(all.equal(unname(out[1L, c("estimates", "se")]), expected)))
    }
    check(fit)
    # Changing session settings after fitting must not reinterpret the fit.
    options(contrasts = c("contr.treatment", "contr.poly"))
    check(fit)
    eff <- model.effects(fit, "D")
    stopifnot(identical(names(eff), levels),
              isTRUE(all.equal(as.numeric(eff), means - mean(means))))
    pw <- pairwise(fit, D)
    stopifnot(identical(pw$labels, levels),
              isTRUE(all.equal(as.numeric(pw$ests), means - mean(means))))
    control <- compare.to.control(fit, D, 1L)
    stopifnot(isTRUE(all.equal(sort(unname(control[, "difference"])),
                               sort(means[-1L] - means[1L]))))
    best <- compare.to.best(fit, D)
    stopifnot(isTRUE(all.equal(sort(unname(best[, "difference"])),
                               sort(means - max(means)))))
    # Existing linear.contrast behaviour refits non-sum-coded models.
    treatment <- nlme::lme(Reaction ~ D, random = ~ 1 | Subject, data = d,
                           subset = Days %in% c(0, 3, 6, 9), na.action = na.omit)
    check(treatment)

    # Explicit data are optional; the fitted formula has a usable environment.
    options(contrasts = c("contr.sum", "contr.poly"))
    no_data <- local({
        used <- droplevels(subset(d, Days %in% c(0, 3, 6, 9) & !is.na(Reaction)))
        Reaction <- used$Reaction
        D <- used$D
        Subject <- used$Subject
        nlme::lme(Reaction ~ D, random = ~ 1 | Subject)
    })
    check(no_data)
    exclude <- nlme::lme(Reaction ~ D, random = ~ 1 | Subject, data = d,
                         subset = Days %in% c(0, 3, 6, 9), na.action = na.exclude)
    check(exclude)

    # Recovered predictors must agree with the original fit, not silently
    # produce contrast estimates from a different design.
    changed <- fit
    changed$data$D[1L] <- "3"
    err <- tryCatch(linear.contrast(changed, D, C), error = identity)
    stopifnot(inherits(err, "error"),
              grepl("fixed fitted values", conditionMessage(err), fixed = TRUE))
})
