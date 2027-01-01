# Changed from 1.4-11 (#4): nlme::lme does not provide model.frame or
# model.matrix methods. These private helpers leave the other model classes
# alone. Assisted by OpenAI Codex; see issue #4 for the original diagnosis.
contrast.model.frame <- function(model)
{
    if (!inherits(model, "lme")) return(model.frame(model))

    # Prefer retained data, and recover the actual fitted rows from groups.
    # getData() may apply the recorded omission before the subset expression.
    data <- model[["data"]]
    if (is.null(data) && !is.null(model$call$data))
        data <- eval(model$call$data, environment(formula(model)))

    rows <- row.names(model$groups)
    if (!is.null(data))
    {
        idx <- match(rows, row.names(data))
        if (anyNA(idx)) stop("Cannot recover the rows used in the lme fit")
        fr <- model.frame(terms(model), data = data[idx, , drop = FALSE],
                          na.action = na.pass, drop.unused.levels = TRUE)
    }
    else
    {
        fr <- model.frame(terms(model), na.action = na.pass)
        idx <- match(rows, row.names(fr))
        if (anyNA(idx)) stop("Cannot recover the rows used in the lme fit")
        fr <- droplevels(fr[idx, , drop = FALSE])
    }
    # model.matrix treats character predictors as factors.
    for (name in names(fr)) {
        if (is.character(fr[[name]])) fr[[name]] <- factor(fr[[name]])
    }
    fr
}

contrast.model.matrix <- function(model)
{
    if (!inherits(model, "lme")) return(model.matrix(model))

    fr <- contrast.model.frame(model)
    # lme saves its contrasts as matrices, independently of session options.
    contrasts <- model$contrasts[intersect(names(model$contrasts), names(fr))]
    mat <- model.matrix(terms(model), fr, contrasts.arg = contrasts)
    if (!identical(colnames(mat), names(nlme::fixef(model))))
        stop("Cannot reconstruct the fixed-effects design matrix of the lme fit")
    if (!isTRUE(all.equal(as.numeric(mat %*% nlme::fixef(model)),
                          as.numeric(model$fitted[, 1L]))))
        stop("The recovered data do not reproduce the fixed fitted values")

    # The existing contrast inference operates on sum coding. Recognize the
    # stored standard sum/treatment matrices by their entries, not current
    # options or coefficient labels. Custom codings are not silently accepted.
    types <- attr(mat, "contrasts")
    for (name in names(types)) {
        coding <- contrasts[[name]]
        if (is.null(coding)) stop("No saved contrasts for lme factor ", name)
        if (is.matrix(coding)) {
            if (isTRUE(all.equal(unname(coding), unname(contr.sum(nlevels(fr[[name]]))))))
                types[[name]] <- "contr.sum"
            else if (isTRUE(all.equal(unname(coding), unname(contr.treatment(nlevels(fr[[name]]))))))
                types[[name]] <- "contr.treatment"
            else
                types[[name]] <- "custom"
        }
    }
    attr(mat, "contrasts") <- types
    mat
}

# update.lme stores the internal, unexported lme.formula call. Refit in the
# formula's environment so a non-sum-coded model can be handled by the existing
# contrast code even if nlme was loaded by namespace and the data were local.
contrast.refit.lme <- function(model, contrasts)
{
    call <- update(model, ~ . + 1, evaluate = FALSE)
    call[[1L]] <- quote(nlme::lme)
    call$contrasts <- contrasts
    if (!is.null(model[["data"]])) call$data <- model[["data"]]
    eval(call, environment(formula(model)))
}

extract.model.bits <- function(model)
{
	# this function finds the bits needed of linear models from several
	# different types (lm, lmer, lme?) and extracts them into a standard
	# form

        thisclass <- class(model)
        if("lme" %in% thisclass)
        {
                useclass <- "lme"
        } else if("lmerMod" %in% thisclass || "merModLmerTest" %in% thisclass)
        {
                useclass <- "lmerMod"
        } else if("lm" %in% thisclass)
        {
                useclass <- "lm"
        }
        else if("bglmm" %in% thisclass) {
            useclass <- "bglmm"
        } else {
                stop("First argument must be fitted object from aov or lm or lme or lmer or bglmm")
        }

	# What bits do we want?
	# presence of intercept
	# contr.sum type of parameterization
	# a list of model terms
	# a list of term labels
	# the classes of variables in model
	# the names of variables in model
	# the number of levels for factors 
	# the labels for the levels of factors


	# NOTE: for mixed effects models, only fixed terms are referenced in the output

	if(useclass == "lme") 
	{
		terms <- model$terms
	} else if (useclass == "bglmm")
	{
		stop("You can't use extract.model.bits with a bglmm")
		
	} else
	{
		terms <- terms(model)
	}

	modmat <- contrast.model.matrix(model)
	all.contr.types <- attr(modmat,"contrasts")
	all.contr.sum <- if (useclass == "lme") {
		all(vapply(all.contr.types, function(x) identical(x, "contr.sum"), logical(1)))
	} else sum(c(all.contr.types!="contr.sum")) < .5

	all.var.names <- labels(attr(terms(model),"factors"))[[1]]
	all.var.levels <- rep(1,length(all.var.names))
	names(all.var.levels) <- all.var.names
	all.var.classes <- rep("numeric",length(all.var.names))
	all.var.labels <- list()
	if(useclass == "mer")
	{
		all.var.classes <- attr(terms,"dataClasses")
		fr <- model@frame
		for(i in 1:length(all.var.classes)) 
		{
			all.var.labels[[ i ]] <- all.var.names[i]
			if(all.var.classes[i] == "factor")
			{
				all.var.levels[i] <- length(unique(fr[ ,i]))
				all.var.labels[[ i ]] <- levels(fr[ ,i ])
			}
		}
		betahats <- model@fixef
	}
	else if(useclass == "lmerMod")
	{
		fr <- model@frame
		for(i in 1:length(all.var.classes)) 
		{
			all.var.labels[[ i ]] <- all.var.names[i]
			thisvar <- fr[,all.var.names[i]]
			if(is.factor(thisvar))
			{
				all.var.classes[i] <- "factor"
				all.var.levels[i] <- length(unique(thisvar))
				all.var.labels[[ i ]] <- levels(thisvar)
			}
		}
		betahats <- lme4::getME(model,"beta")
	}
	else if(useclass == "lme")
	{
		fr <- contrast.model.frame(model)
		for(i in 1:length(all.var.classes))
		{
			all.var.labels[[ i ]] <- all.var.names[i]
			thisvar <- fr[[all.var.names[i]]]
			if(is.factor(thisvar)) 
			{
				all.var.classes[i] <- "factor"
				if(length(thisvar) == 1)
				{
					warning(paste("Could not find variable",all.var.names[i],"to determine labeling"))
				}
				all.var.labels[[ i ]] <- levels(thisvar)
				all.var.levels[[ i ]] <- length(levels(thisvar))
			}
		}
		betahats <- nlme::fixef(model) # nlme::fixef(model)
	}
	else # lm
	{
		all.var.classes <- attr(terms,"dataClasses")
		factor.levels <- sapply(model$xlevels,length)
		all.var.levels[all.var.classes=="factor"] <- factor.levels
		for(i in 1:length(all.var.classes))
		{
			all.var.labels[[ i ]] <- all.var.names[i]
			if(all.var.classes[i] == "factor")
			{
				all.var.labels[[ i ]] <- model$xlevels[[ all.var.names[i] ]]
			}
		}
		betahats <- coefficients(model)
	}
	
	all.term.labels <- attr(terms,"term.labels")


	list(has.intercept=(attr(terms,"intercept") == 1),
		all.contr.types=all.contr.types,
		all.contr.sum=all.contr.sum,
		all.var.names=all.var.names,
		all.var.classes=all.var.classes,
		all.var.levels=all.var.levels,
		all.var.labels=all.var.labels,
		all.term.labels=all.term.labels,
		vars.in.all.terms=attr(terms,"factors"),
		fixed.term.assignments=attr(modmat,"assign"),
		betahats=betahats
		 )
		
}

