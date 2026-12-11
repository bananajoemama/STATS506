# 02_models.R -- survey-weighted models, marginal effects, sensitivity checks
suppressMessages({
  library(survey); library(dplyr); library(tidyr); library(marginaleffects)
})
options(survey.lonely.psu = "adjust", marginaleffects_safe = FALSE)

d <- readRDS("data/gss_clean.rds")

inst <- c(consci = "Science", conmedic = "Medicine",
          conbus = "Major companies", conclerg = "Organized religion")
covs <- c("party", "college", "age", "female", "raceeth", "region", "mode3")

des_full <- svydesign(ids = ~psu, strata = ~stratum, weights = ~wtssnrps,
                      nest = TRUE, data = d)

rhs_main <- "period * party * college + poly(age, 2) + female + raceeth + region + mode3"

# build analytic domain: confidence ballots (B, C), complete outcome + covariates
domain <- function(y, party_var = "party", extra = TRUE) {
  ok <- d$ballot %in% 2:3 & !is.na(d[[y]]) &
        complete.cases(d[, setdiff(covs, "party")]) & !is.na(d[[party_var]])
  subset(des_full, ok & extra)
}

per <- levels(d$period)
RD  <- list(party = c("Democrat", "Republican"))

# Rep - Dem gap in P(great deal), by period (and by period x college),
# plus the change in the gap relative to pre-pandemic (difference-in-differences)
gap_summary <- function(m, by_college = FALSE) {
  by <- if (by_college) c("period", "college") else "period"
  g  <- avg_comparisons(m, variables = RD, by = by, wts = "(weights)")
  g  <- as.data.frame(g) |> arrange(match(period, per))
  if (by_college) g <- arrange(g, college, match(period, per))
  g
}

did <- function(m, by_college = FALSE) {
  # hypotheses on the gap estimates: Acute - Pre, Post - Pre, Post - Acute
  g <- avg_comparisons(m, variables = RD,
                       by = if (by_college) c("college", "period") else "period",
                       wts = "(weights)")
  gd <- as.data.frame(g)
  idx <- function(p, c = NULL) {
    w <- gd$period == p
    if (!is.null(c)) w <- w & gd$college == c
    which(w)
  }
  mk <- function(a, b) {
    v <- rep(0, nrow(gd)); v[a] <- 1; v[b] <- -1; v
  }
  if (!by_college) {
    M <- cbind(mk(idx(per[2]), idx(per[1])), mk(idx(per[3]), idx(per[1])),
               mk(idx(per[3]), idx(per[2])))
    colnames(M) <- c("Acute - Pre", "Post - Pre", "Post - Acute")
  } else {
    cols <- list(); nm <- c()
    for (cc in c("No BA", "BA+")) {
      cols[[length(cols) + 1]] <- mk(idx(per[2], cc), idx(per[1], cc)); nm <- c(nm, paste(cc, "Acute - Pre"))
      cols[[length(cols) + 1]] <- mk(idx(per[3], cc), idx(per[1], cc)); nm <- c(nm, paste(cc, "Post - Pre"))
    }
    # triple difference: (BA+ change) - (No BA change)
    cols[[5]] <- cols[[3]] - cols[[1]]; nm <- c(nm, "BA+ minus No BA: Acute - Pre")
    cols[[6]] <- cols[[4]] - cols[[2]]; nm <- c(nm, "BA+ minus No BA: Post - Pre")
    M <- do.call(cbind, cols); colnames(M) <- nm
  }
  h <- hypotheses(g, hypothesis = M)
  out <- as.data.frame(h)
  out$contrast <- colnames(M)
  out
}

fit_all <- function(y_suffix = "_hi", rhs = rhs_main, party_var = "party",
                    extra = TRUE, label = "Main") {
  res <- list()
  for (v in names(inst)) {
    y   <- paste0(v, y_suffix)
    dd  <- domain(y, party_var, extra)
    if (party_var != "party") dd$variables$party <- dd$variables[[party_var]]
    m   <- svyglm(as.formula(paste(y, "~", rhs)), design = dd, family = quasibinomial())
    wt <- regTermTest(m, ~ period:party + period:party:college, method = "Wald")
    res[[v]] <- list(
      model = m, n = nrow(dd),
      preds = as.data.frame(avg_predictions(m, by = c("period", "party"), wts = "(weights)")),
      preds_edu = as.data.frame(avg_predictions(m, by = c("period", "party", "college"), wts = "(weights)")),
      gap = gap_summary(m), gap_edu = gap_summary(m, TRUE),
      did = did(m), did_edu = did(m, TRUE),
      wald = c(F = unname(wt$Ftest), df = wt$df, ddf = wt$ddf, p = unname(wt$p)),
      label = label
    )
    cat(label, "-", inst[v], "n =", nrow(dd), "\n")
  }
  res
}

set.seed(506)
main <- fit_all()

# ---- sensitivity checks ------------------------------------------------------
rhs_nomode <- sub(" \\+ mode3", "", rhs_main)
rhs_inper  <- sub(" \\+ mode3", "", rhs_main)

s_nomode <- fit_all(rhs = rhs_nomode, label = "No mode control")
s_inper  <- fit_all(rhs = rhs_inper, extra = d$mode3 %in% "In-person",
                    label = "In-person interviews only")
s_strict <- fit_all(party_var = "party_strict", label = "Strict party ID (leaners = Ind.)")

# within web/multimode: only Acute vs Post can be compared
web_check <- lapply(names(inst), function(v) {
  y  <- paste0(v, "_hi")
  dd <- domain(y, extra = d$mode3 %in% "Web/multimode" & d$year >= 2021)
  m  <- svyglm(as.formula(paste(y, "~ period * party * college + poly(age, 2) + female + raceeth + region")),
               design = dd, family = quasibinomial())
  g  <- avg_comparisons(m, variables = RD, by = "period", wts = "(weights)")
  data.frame(inst = inst[v], as.data.frame(g)[, c("period", "estimate", "std.error")], n = nrow(dd))
}) |> bind_rows()

# ---- ordinal proportional-odds models (svyolr) --------------------------------
# Change in the Rep-Dem log-odds gap relative to pre, by college group
ord <- lapply(names(inst), function(v) {
  y  <- paste0(v, "_ord")
  dd <- domain(y)
  m  <- svyolr(as.formula(paste(y, "~", rhs_main)), design = dd)
  b  <- coef(m)
  cn <- names(b)
  L  <- function(terms) { w <- setNames(rep(0, length(b)), cn); w[terms] <- 1; w }
  rows <- list()
  for (p in per[2:3]) {
    t1 <- paste0("period", p, ":partyRepublican")
    t2 <- paste0("period", p, ":partyRepublican:collegeBA+")
    rows[[length(rows) + 1]] <- c(group = "No BA", period = p, L = list(L(t1)))
    rows[[length(rows) + 1]] <- c(group = "BA+",   period = p, L = list(L(c(t1, t2))))
  }
  out <- lapply(rows, function(r) {
    est <- sum(r$L * b); se <- sqrt(drop(t(r$L) %*% vcov(m) %*% r$L))
    data.frame(inst = inst[v], group = r$group, contrast = paste(sub(" .*", "", r$period), "- Pre"),
               logodds = est, se = se)
  }) |> bind_rows()
  # joint Wald test of all period x party terms
  idx <- grep("^period.*:partyRepublican|^period.*:partyIndependent", cn)
  W   <- drop(t(b[idx]) %*% solve(vcov(m)[idx, idx]) %*% b[idx])
  out$wald_chisq <- W; out$wald_df <- length(idx)
  out$wald_p <- pchisq(W, length(idx), lower.tail = FALSE); out$n <- nrow(dd)
  cat("svyolr -", inst[v], "\n")
  out
}) |> bind_rows()

# marginaleffects data frames carry the fitted model as an attribute -> drop it
lean <- function(x) {
  if (is.data.frame(x)) return(as.data.frame(lapply(x, function(c) {
    attributes(c) <- attributes(c)[intersect(names(attributes(c)), c("levels", "class", "names"))]; c
  })))
  if (is.list(x)) return(lapply(x, lean))
  x
}
strip <- function(res) lean(lapply(res, function(r) { r$model <- NULL; r }))
saveRDS(list(inst = inst, main = strip(main), s_nomode = strip(s_nomode),
             s_inper = strip(s_inper), s_strict = strip(s_strict),
             web_check = web_check, ord = ord,
             main_coefs = lapply(main, function(r) summary(r$model)$coefficients)),
        "output/results.rds")
cat("done\n")
