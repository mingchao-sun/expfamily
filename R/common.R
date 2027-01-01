# Helpers shared by the experiment analyses.

ex_fmt <- function(x, d = 3) formatC(x, format = "f", digits = d, drop0trailing = TRUE)

ex_guard <- function(expr) tryCatch(expr, error = function(e) jmvcore::reject(conditionMessage(e), code = ""))

ex_show_text <- function(results, opts, key) {
    if (isTRUE(opts$showGuide)) results$guide$setContent(ex_guide_html(key))
    if (isTRUE(opts$showHelp)) results$helpText$setContent(ex_notes_html(key))
}

# Treatment variable as a factor whose first level is the control group (the stated value, else the smallest value or first level).
ex_arm <- function(x, control = "") {
    f <- if (is.factor(x)) droplevels(x) else factor(x, levels = sort(unique(x[!is.na(x)])))
    lv <- levels(f)
    if (length(lv) < 2) stop(xl("The treatment needs at least two groups."), call. = FALSE)
    if (length(lv) > 12) stop(xl("The treatment has more than 12 groups."), call. = FALSE)
    control <- trimws(control %||% "")
    if (nzchar(control)) {
        if (!control %in% lv) stop(sprintf(xl("The control group value '%s' is not among the treatment values (%s)."), control, paste(lv, collapse = ", ")), call. = FALSE)
        f <- stats::relevel(f, ref = control)
    }
    f
}
`%||%` <- function(a, b) if (is.null(a)) b else a

ex_num <- function(v, label) {
    if (is.factor(v)) stop(sprintf(xl("The %s must be a numeric variable (set its type to Continuous in the Data tab)."), label), call. = FALSE)
    out <- as.numeric(v)
    if (any(is.infinite(out), na.rm = TRUE)) stop(sprintf(xl("The %s has infinite values."), label), call. = FALSE)
    out
}

# Covariates as a numeric matrix (nominal variables become dummies; missing values kept as NA; constant columns dropped).
ex_covmat <- function(data, covs) {
    if (length(covs) == 0) return(NULL)
    df <- data[, covs, drop = FALSE]
    for (v in covs) if (is.factor(df[[v]])) df[[v]] <- droplevels(df[[v]]) else df[[v]] <- ex_num(df[[v]], paste("covariate", v))
    mm <- stats::model.matrix(stats::reformulate(paste0("`", covs, "`")), stats::model.frame(stats::reformulate(paste0("`", covs, "`")), df, na.action = stats::na.pass))[, -1, drop = FALSE]
    mm[, apply(mm, 2, function(z) stats::sd(z, na.rm = TRUE)) > 0, drop = FALSE]
}

# Rows with every needed variable present; returns outcome, arm, covariates, block and cluster for those rows.
ex_prepare <- function(data, outcome, treat, control, covs = NULL, block = NULL, cluster = NULL) {
    if (is.null(outcome) || is.null(treat)) stop(xl("Select an outcome and a treatment."), call. = FALSE)
    if (length(intersect(covs, c(outcome, treat, block, cluster)))) stop(xl("A variable can sit in one box only."), call. = FALSE)
    arm <- ex_arm(data[[treat]], control)
    y <- ex_num(data[[outcome]], "outcome")
    X <- ex_covmat(data, covs)
    bl <- if (!is.null(block)) factor(data[[block]]) else NULL
    cl <- if (!is.null(cluster)) factor(data[[cluster]]) else NULL
    ok <- stats::complete.cases(y, arm, if (!is.null(X)) X, bl, cl)
    n_drop <- sum(!ok)
    if (sum(ok) < 10) stop(xl("Fewer than 10 complete observations."), call. = FALSE)
    arm <- droplevels(arm[ok])
    if (nlevels(arm) < 2) stop(xl("The treatment needs at least two groups among the complete observations."), call. = FALSE)
    list(y = y[ok], arm = arm, X = if (!is.null(X)) X[ok, , drop = FALSE] else NULL, block = if (!is.null(bl)) droplevels(bl[ok]) else NULL,
         cluster = if (!is.null(cl)) droplevels(cl[ok]) else NULL, n = sum(ok), n_drop = n_drop)
}

# Drop the missing (NA or NaN) numeric entries of a row so that jamovi shows the empty cell (a dot) instead of the text "NaN".
nonan <- function(v) v[!vapply(v, function(x) length(x) == 1L && is.numeric(x) && is.na(x), logical(1))]


# ---- translation of strings built in R code -----------------------------------------------
# jmvcore::. () only works inside an R6 method; the helpers of this module are plain functions,
# so every analysis entry point and plot method stores a translator here first (ex_tr_set(self)).
.ex_i18n <- new.env()
ex_tr_set <- function(self) {
    .ex_i18n$f <- function(text) tryCatch(self$options$translate(text), error = function(e) text)
    invisible(NULL)
}
xl <- function(text) {
    f <- .ex_i18n$f
    if (is.null(f)) text else f(text)
}
# A warning at the top of the results.
ex_warn <- function(self, name, msg) {
    tryCatch(self$results$insert(1, jmvcore::Notice$new(self$options, name = name, type = jmvcore::NoticeType$WARNING, content = msg)),
             error = function(e) NULL)
    invisible(NULL)
}
