# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 08 (v1.2; 18 November 2026)
# DESIGN-BASED REGRESSION ENGINE AND IMPLEMENTATION VALIDATION
# =============================================================================
# PURPOSE AND GOVERNANCE
# Validate a NEW v2.4 model-mask and factor-coding handoff while preserving the
# historical Script 07 v2.1 audit unchanged. Then validate the design-based
# Fay-BRR/10-plausible-value numerical engine against survey and mitools.
#
# IMPORTANT: The archived Script 07 model catalogue supplies researcher-approved
# scenario membership; its v2.1 masks are historical evidence ONLY. This script
# independently rebuilds those original masks and NEW v2.4 masks, checks all
# relevant source changes against an approved six-variable correction allowlist,
# audits sample/matrix differences, and stores NEW provenance-locked mask objects.
# It does NOT refit the original 53-model Script 07 audit or estimate approved
# substantive achievement models, infer causal effects, impute or edit source data.
#
# PISA: 10 plausible values in each achievement domain; final W_FSTUWT and all
# 80 W_FSTURWT1:80 with BRR Fay k=.5, coefficient covariance factor .05.
# The numerical demonstration uses only a reduced non-substantive formula on
# newly rebuilt O1 eligibility samples. Never publish its estimates.
#
# G04 independent numerical benchmark, G01–G16 researcher decisions and the
# Script 05 candidate holds remain authoritative; updated 274-register metadata
# is checked for consistency but never automatically selects regressors.
#
# Production use remains prohibited until manual review of Script 08 output
# and separate researcher authorisation. Finite-df multivariate joint inference,
# moderation, HLM weights, multiplicity and sensitivity decisions remain gated.
#
# Dependencies: base R + survey + mitools. No package auto-installation.
# Project root execution: source('scripts/.../08_design_based_regression_functions_validation.R')
# To load functions only, set RUN_SCRIPT08_AUTOMATICALLY <- FALSE beforehand.
# No overwrites; unique run directory. Source RDS/CSV files remain read-only.
# =============================================================================

stage2_p2_assert <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
  invisible(TRUE)
}

stage2_p2_approx <- function(x, y, tolerance = 2e-6) {
  is.numeric(x) && is.numeric(y) && identical(dim(x), dim(y)) &&
    length(x) == length(y) && all(is.finite(x)) && all(is.finite(y)) &&
    all(abs(as.numeric(x) - as.numeric(y)) <=
          tolerance * pmax(1, abs(as.numeric(x)), abs(as.numeric(y))))
}

stage2_p2_psd <- function(v, tolerance = 1e-8) {
  is.matrix(v) && nrow(v) == ncol(v) &&
    all(is.finite(v)) &&
    max(abs(v - t(v))) <= tolerance * max(1, max(abs(v))) &&
    min(eigen((v + t(v))/2, symmetric = TRUE, only.values = TRUE)$values) >=
    -tolerance * max(1, max(abs(v)))
}

stage2_p2_pv_columns <- function(domain) {
  stage2_p2_assert(domain %in% c('MATH', 'READ', 'SCIE'),
                   'Outcome must be MATH, READ or SCIE.')
  paste0('PV', seq_len(10L), domain)
}

stage2_p2_rep_columns <- function() paste0('W_FSTURWT', seq_len(80L))

# Enforce a fixed sample BEFORE computing point estimates and all replicates.
# Factor treatment contrasts are supplied by Script 07; never rediscover them.
stage2_p2_preflight <- function(frame, predictors, domain) {
  pvs <- stage2_p2_pv_columns(domain)
  rep_cols <- stage2_p2_rep_columns()
  needed <- c(pvs, 'W_FSTUWT', rep_cols, 'school_id', predictors)
  stage2_p2_assert(is.data.frame(frame) && !anyDuplicated(names(frame)) &&
                     all(needed %in% names(frame)), 'Preflight: missing/duplicate frame columns.')
  stage2_p2_assert(length(predictors) > 0L &&
                     !anyDuplicated(predictors) && all(nzchar(predictors)),
                   'Preflight: predictors must be unique nonempty strings.')
  stage2_p2_assert(nrow(frame) >= 100L, 'Insufficient demonstration sample.')
  stage2_p2_assert(all(vapply(frame[pvs], function(x)
    is.numeric(x) && all(is.finite(x)), logical(1))),
    'Some plausible values are unavailable or nonnumeric.')
  w <- frame$W_FSTUWT
  rw <- as.matrix(frame[rep_cols])
  stage2_p2_assert(is.numeric(w) && all(is.finite(w) & w > 0),
                   'Invalid final student weights; do not silently drop observations.')
  stage2_p2_assert(is.numeric(rw) && all(is.finite(rw) & rw >= 0) &&
                     all(colSums(rw) > 0), 'Invalid Fay-BRR replicate weights.')
  stage2_p2_assert(all(vapply(frame[predictors], function(x)
    if (is.numeric(x)) all(is.finite(x)) else all(!is.na(x)), logical(1))),
    'Predictor missingness: use the approved Script 07 mask; no implicit na.omit.')
  stage2_p2_assert(!anyNA(frame$school_id) &&
                     length(unique(as.character(frame$school_id))) >= 100L,
                   'Missing school IDs or too few schools for validation.')
  fm <- stats::reformulate(predictors, response = pvs[1L])
  X <- stats::model.matrix(fm, data = frame)
  stage2_p2_assert(nrow(X) == nrow(frame) && !anyNA(X) &&
                     all(is.finite(X)) && qr(X)$rank == ncol(X),
                   'Preflight: transformed model matrix is rank deficient/nonfinite.')
  stage2_p2_assert(ncol(X) < 80L,
                   'Replicate covariance cannot have robust rank for 80 Fay replicates.')
  list(formula = fm, x = X, coefficients = colnames(X),
       term_labels = attr(stats::terms(fm), 'term.labels'),
       assign = attr(X, 'assign'),
       n = nrow(frame), schools = length(unique(as.character(frame$school_id))),
       domain = domain, predictors = predictors, pv_cols = pvs,
       rep_cols = rep_cols)
}

# Verify a future Script 09+ frame has EXACTLY the Script 07-approved rows,
# order, weights, plausible values and transformed values. This is a second
# protection after the Script 07 masked-frame extractor; a custom extractor
# must not be able to silently swap students or change weight values.
stage2_p2_assert_approved_frame <- function(bundle, frame, model, domain,
                                            comparison = NULL) {
  stage2_p2_assert(is.list(bundle) &&
                     identical(bundle$specifications$version, 'script08_v1_2_v24_masks') &&
                     is.data.frame(bundle$analysis_view) && is.data.frame(frame),
                   'Production frame requires a verified Script 08 v1.2 current-data handoff.')
  key <- paste(model, domain, sep='__')
  mask <- bundle$specifications$model_masks[[key]]
  stage2_p2_assert(is.logical(mask) && !anyNA(mask) &&
                     length(mask) == nrow(bundle$analysis_view),
                   'Saved approved model mask is invalid.')
  if (!is.null(comparison)) {
    cm <- bundle$specifications$common_sample_masks[[
      paste(comparison, domain, sep='__')]]
    stage2_p2_assert(is.logical(cm) && !anyNA(cm) &&
                       length(cm) == length(mask) && all(!cm | mask),
                     'Saved common-sample mask is invalid or not nested in model mask.')
    mask <- cm
  }
  canonical <- bundle$analysis_view[mask, , drop=FALSE]
  spec <- bundle$specifications$formulas[[model]]
  pvs <- stage2_p2_pv_columns(domain)
  core <- c('student_id', 'school_id', 'W_FSTUWT',
            stage2_p2_rep_columns(), pvs)
  needed <- c(core, spec$source_variables)
  stage2_p2_assert(nrow(frame) == nrow(canonical) &&
                     !anyDuplicated(names(frame)) && all(needed %in% names(frame)),
                   'Production frame changed its size or required columns.')
  stage2_p2_assert(identical(as.character(frame$student_id),
                             as.character(canonical$student_id)) &&
                     identical(as.character(frame$school_id),
                               as.character(canonical$school_id)),
                   'Production frame student or school ID sequence differs from approved mask.')
  for (nm in c('W_FSTUWT',stage2_p2_rep_columns(),pvs)) {
    stage2_p2_assert(identical(as.numeric(frame[[nm]]),
                               as.numeric(canonical[[nm]])),
                     paste('Production frame changed original design/PV values:',nm))
  }
  for (nm in spec$source_variables) {
    a <- frame[[nm]]; b <- canonical[[nm]]
    same <- if (is.factor(a) || is.factor(b))
      is.factor(a) && is.factor(b) && !is.ordered(a) && !is.ordered(b) &&
      identical(as.character(a), as.character(b)) &&
      identical(levels(a), levels(droplevels(b))) &&
      identical(unname(as.matrix(stats::contrasts(a))),
                unname(as.matrix(stats::contr.treatment(levels(a),base=1L))))
    else identical(a, b)
    stage2_p2_assert(same,
                     paste('Production frame changed G10-transformed predictor coding:',nm))
  }
  invisible(TRUE)
}

# Negative controls deliberately corrupt ONLY temporary copies. The four
# expected failures prove that invalid weights, a missing PV, an unavailable
# predictor and an absent replicate column cannot pass preflight.
stage2_p2_negative_preflight_tests <- function(frame, predictors, domain) {
  test <- function(label, bad, expected_message) {
    msg <- tryCatch({ stage2_p2_preflight(bad,predictors,domain);
      'UNEXPECTED_ACCEPTANCE' },
      error=function(e) conditionMessage(e))
    stage2_p2_assert(grepl(expected_message,msg,fixed=TRUE),
                     paste('Negative control did not reject correctly:',label,'response:',msg))
    data.frame(test=label,status='PASS_EXPECTED_REJECTION',
               reason=expected_message,stringsAsFactors=FALSE)
  }
  a <- frame; a$W_FSTUWT[1L] <- NA_real_
  b <- frame; b[[stage2_p2_pv_columns(domain)[1L]]][1L] <- NA_real_
  c <- frame; c[[predictors[1L]]][1L] <- NA
  d <- frame; d[[stage2_p2_rep_columns()[80L]]] <- NULL
  do.call(rbind,list(
    test('nonfinite_final_weight',a,'Invalid final student weights'),
    test('missing_plausible_value',b,'Some plausible values are unavailable'),
    test('missing_predictor',c,'Predictor missingness'),
    test('missing_80th_replicate',d,'Preflight: missing/duplicate frame columns')
  ))
}

# A single PV: full-sample weighted least squares + all 80 pre-computed
# replicate student weights, with the identical design matrix / rows.
# For PISA 2022 Fay k=0.5: U_m = 0.05 * D D', where the 80 columns of
# D contain (replicate_beta - full_sample_beta). Diagonal-only inference
# would discard covariances needed for factors, moderation and block tests.
stage2_p2_manual_one_pv <- function(frame, preflight, pv_col) {
  stage2_p2_assert(pv_col %in% preflight$pv_cols, 'Unapproved PV name.')
  X <- preflight$x
  y <- frame[[pv_col]]
  w <- frame$W_FSTUWT
  rw <- as.matrix(frame[, preflight$rep_cols, drop = FALSE])
  fit_one <- function(weights) {
    fit <- stats::lm.wfit(x = X, y = y, w = weights,
                          singular.ok = FALSE)
    stage2_p2_assert(fit$rank == ncol(X) &&
                       length(fit$coefficients) == ncol(X) &&
                       all(is.finite(fit$coefficients)),
                     'Full/replicate weighted fit aliased or failed; stop, do not remove terms.')
    unname(fit$coefficients)
  }
  beta <- fit_one(w)
  replicate_betas <- vapply(seq_len(ncol(rw)),
                            function(j) fit_one(rw[, j]),
                            numeric(length(beta)))
  stage2_p2_assert(is.matrix(replicate_betas) &&
                     identical(dim(replicate_betas), c(length(beta), 80L)),
                   'Expected exact coefficient-by-replicate matrix (p x 80).')
  differences <- sweep(replicate_betas, 1L, beta, FUN = '-')
  U <- 0.05 * tcrossprod(differences)
  dimnames(U) <- list(preflight$coefficients, preflight$coefficients)
  names(beta) <- preflight$coefficients
  stage2_p2_assert(stage2_p2_psd(U), 'Manual BRR covariance is not PSD.')
  list(beta = beta, U = U, pv = pv_col, n = preflight$n,
       n_replicates = 80L, fay = 0.5,
       replicate_variance_factor = 0.05)
}

# A separate established implementation, explicitly matching G04. Do not
# pass final weights as conventional weights to an ordinary lmer/lm model.
stage2_p2_survey_design <- function(frame) {
  stage2_p2_assert(requireNamespace('survey', quietly = TRUE),
                   'survey package is required: install.packages("survey").')
  reps <- stage2_p2_rep_columns()
  design <- survey::svrepdesign(
    data = frame, weights = ~W_FSTUWT,
    repweights = frame[reps], type = 'Fay', rho = 0.5,
    combined.weights = TRUE, mse = TRUE)
  stage2_p2_assert(stage2_p2_approx(as.numeric(design$scale), 0.05) &&
                     isTRUE(design$mse) && identical(design$type, 'Fay') &&
                     isTRUE(all.equal(as.numeric(design$rho),0.5)) &&
                     identical(design$combined.weights, TRUE),
                   'Independent survey design does not match Fay/rho/combined/mse configuration.')
  design
}

stage2_p2_survey_one_pv <- function(design, predictors, pv_col) {
  form <- stats::reformulate(predictors, response = pv_col)
  fit <- survey::svyglm(form, design = design, family = stats::gaussian(),
                        rescale = FALSE, na.action = stats::na.fail)
  beta <- stats::coef(fit)
  U <- stats::vcov(fit)
  stage2_p2_assert(is.numeric(beta) && !anyNA(beta) &&
                     all(is.finite(beta)) && all(is.finite(U)),
                   'Independent survey fit yielded missing/aliased coefficients.')
  list(beta = beta, U = U)
}

# Multivariate pooling: M=10; do not average PVs before model fitting.
# Qbar = mean_m(beta_m); Ubar=mean_m(U_m); B=cov_m(beta_m);
# T=Ubar+(1+1/M)B. The FULL T matrix is carried to later term tests.
stage2_p2_pool_pvs <- function(per_pv) {
  M <- length(per_pv)
  stage2_p2_assert(M == 10L, 'All ten plausible values are mandatory.')
  nm <- names(per_pv[[1L]]$beta)
  stage2_p2_assert(length(nm) > 0L &&
                     all(vapply(per_pv, function(z)
                       identical(names(z$beta), nm) &&
                         identical(rownames(z$U), nm) &&
                         identical(colnames(z$U), nm) &&
                         stage2_p2_psd(z$U), logical(1))),
                   'Per-PV beta and covariance names/order differ across ten fits.')
  q <- do.call(rbind, lapply(per_pv, function(z) unname(z$beta)))
  Qbar <- colMeans(q)
  names(Qbar) <- nm
  Ubar <- Reduce('+', lapply(per_pv, `[[`, 'U')) / M
  B <- stats::cov(q)
  B <- matrix(B, nrow = length(nm), ncol = length(nm),
              dimnames = list(nm, nm))
  Tmat <- Ubar + (1 + 1 / M) * B
  stage2_p2_assert(stage2_p2_psd(B) && stage2_p2_psd(Tmat) &&
                     all(diag(Tmat) > 0), 'PV pooling yielded invalid covariance.')
  list(beta = Qbar, Ubar = Ubar, B = B, T = Tmat, M = M,
       standard_error = setNames(sqrt(diag(Tmat)), nm))
}

# Optional finite-df coefficient inference is EXPLICITLY labelled a
# sensitivity/implementation method, not a pre-authorised paper choice.
# df_complete=NULL => large-sample Rubin df. For non-NULL finite
# design-based complete-data df use Barnard–Rubin adjustment; substantive
# df_complete choice, CI and BH families require researcher approval later.
stage2_p2_coefficient_inference <- function(pooled, df_complete = Inf) {
  stage2_p2_assert(length(df_complete) == 1L &&
                     (is.infinite(df_complete) || (is.finite(df_complete) &&
                                                     df_complete > 2)), 'Invalid complete-data degrees of freedom.')
  within <- diag(pooled$Ubar)
  between <- diag(pooled$B)
  total <- diag(pooled$T)
  M <- pooled$M
  stage2_p2_assert(all(is.finite(within) & within > 0) &&
                     all(is.finite(between) & between >= 0) &&
                     all(is.finite(total) & total > 0),
                   'Coefficient inference requires positive within-PV variances.')
  r <- (1 + 1 / M) * between / within
  gamma <- (1 + 1 / M) * between / total
  df_old <- ifelse(r == 0, Inf, (M - 1) * (1 + 1 / r)^2)
  if (is.finite(df_complete)) {
    df_obs <- ((df_complete + 1) / (df_complete + 3)) *
      df_complete * (1 - gamma)
    df <- 1 / (1 / df_old + 1 / df_obs)
    method <- 'BARNARD_RUBIN_SENSITIVITY_NOT_FINAL'
  } else {
    df <- df_old
    method <- 'RUBIN_LARGE_SAMPLE_SENSITIVITY_NOT_FINAL'
  }
  tval <- pooled$beta / sqrt(total)
  p <- 2 * stats::pt(-abs(tval), df = df)
  crit <- stats::qt(0.975, df = df)
  data.frame(term = names(pooled$beta), estimate = unname(pooled$beta),
             se = sqrt(total), t = unname(tval), df = unname(df),
             p_method = method, p_unadjusted = unname(p),
             ci_lower = unname(pooled$beta - crit * sqrt(total)),
             ci_upper = unname(pooled$beta + crit * sqrt(total)),
             stringsAsFactors = FALSE)
}

# Algebraic pooled Wald quadratic for a coefficient group. This returns a
# DIAGNOSTIC asymptotic chi-squared p-value ONLY. It does NOT assert the
# denominator df/p-value is publishable for finite PISA replicate df;
# D1-style multiple-parameter df requires an independent follow-up gate.
stage2_p2_joint_wald_diagnostic <- function(pooled, coefficient_names) {
  idx <- match(coefficient_names, names(pooled$beta))
  stage2_p2_assert(length(idx) > 0L && all(!is.na(idx)) &&
                     !anyDuplicated(idx), 'Joint test has missing/duplicate coefficient names.')
  beta <- pooled$beta[idx]
  Tsub <- pooled$T[idx, idx, drop = FALSE]
  stage2_p2_assert(qr(Tsub)$rank == length(idx),
                   'Joint Wald covariance not invertible; no pseudoinverse fallback.')
  chi <- as.numeric(crossprod(beta, solve(Tsub, beta)))
  stage2_p2_assert(is.finite(chi) && chi >= 0, 'Invalid Wald quadratic.')
  data.frame(df_num = length(idx), quadratic = chi,
             F_quadratic_over_q = chi / length(idx),
             asymptotic_chisq_p_DIAGNOSTIC = stats::pchisq(
               chi, df = length(idx), lower.tail = FALSE),
             denominator_df_status = 'UNVALIDATED_FOR_PUBLICATION',
             stringsAsFactors = FALSE)
}

stage2_p2_term_coefficient_names <- function(preflight, term) {
  which_term <- match(term, preflight$term_labels)
  stage2_p2_assert(!is.na(which_term), paste('Term not in validated model:', term))
  nm <- preflight$coefficients[preflight$assign == which_term]
  stage2_p2_assert(length(nm) > 0L, 'Term has no estimable columns.')
  nm
}

# Tested engine for later model scripts. The default is validation-only.
# Production use requires explicit prior researcher approval plus matching
# future runner gate; Script 08 itself NEVER calls substantive mode.
stage2_p2_fit_ten_pvs <- function(frame, predictors, domain,
                                  purpose = c('validation', 'substantive'),
                                  substantive_authorised = FALSE,
                                  independently_crosscheck = FALSE) {
  purpose <- match.arg(purpose)
  if (purpose == 'substantive')
    stage2_p2_assert(isTRUE(substantive_authorised),
                     'Substantive inference is not authorised until Script 08 review passes.')
  pf <- stage2_p2_preflight(frame, predictors, domain)
  reference <- if (isTRUE(independently_crosscheck))
    stage2_p2_survey_design(frame) else NULL
  manual <- vector('list', 10L)
  surveys <- if (!is.null(reference)) vector('list', 10L) else NULL
  checks <- vector('list', 10L)
  for (i in seq_len(10L)) {
    nm <- pf$pv_cols[i]
    manual[[i]] <- stage2_p2_manual_one_pv(frame, pf, nm)
    if (!is.null(reference)) {
      surveys[[i]] <- stage2_p2_survey_one_pv(reference, predictors, nm)
      # Reorder by explicit model.matrix term names; never compare by position
      # if an expected coefficient has been dropped by the reference engine.
      same_names <- identical(names(surveys[[i]]$beta),
                              names(manual[[i]]$beta)) &&
        identical(rownames(surveys[[i]]$U), names(manual[[i]]$beta)) &&
        identical(colnames(surveys[[i]]$U), names(manual[[i]]$beta))
      beta_match <- same_names && stage2_p2_approx(
        as.numeric(manual[[i]]$beta), as.numeric(surveys[[i]]$beta))
      U_match <- same_names && stage2_p2_approx(
        unname(manual[[i]]$U), unname(surveys[[i]]$U))
      checks[[i]] <- data.frame(domain = domain, pv = i,
                                n = nrow(frame), schools = pf$schools,
                                coefficients = length(pf$coefficients),
                                coefficient_names_identical = same_names,
                                beta_match = beta_match, full_covariance_match = U_match,
                                max_beta_abs_diff = if (same_names) max(abs(manual[[i]]$beta -
                                                                              surveys[[i]]$beta)) else NA_real_,
                                max_covariance_abs_diff = if (same_names) max(abs(
                                  manual[[i]]$U - surveys[[i]]$U)) else NA_real_,
                                stringsAsFactors = FALSE)
      stage2_p2_assert(beta_match && U_match,
                       paste('Manual-vs-survey FULL covariance cross-check failed:', nm))
    }
  }
  pooled <- stage2_p2_pool_pvs(manual)
  independent_pool <- if (!is.null(reference))
    stage2_p2_pool_pvs(surveys) else NULL
  if (!is.null(independent_pool)) {
    stage2_p2_assert(stage2_p2_approx(unname(pooled$beta),
                                      unname(independent_pool$beta)) &&
                       stage2_p2_approx(unname(pooled$T), unname(independent_pool$T)),
                     paste('Manual-vs-survey ten-PV pooled FULL covariance fails:', domain))
  }
  list(preflight = pf, manual = manual, survey = surveys,
       pooled = pooled, independent_pool = independent_pool,
       survey_reference_degf_diagnostic = if (is.null(reference)) NA_real_
       else as.numeric(survey::degf(reference)),
       comparisons = if (is.null(reference)) NULL else do.call(rbind, checks),
       purpose = purpose)
}

# Verify the entire Rubin-pooling covariance matrix against an independent
# package. survey depends on mitools, but this is explicitly checked.
stage2_p2_mitools_crosscheck <- function(fitted) {
  stage2_p2_assert(requireNamespace('mitools', quietly = TRUE),
                   'mitools required for independent pooling: install.packages("mitools").')
  stage2_p2_assert(length(fitted$survey) == 10L,
                   'Independent survey per-PV fits required.')
  mi <- mitools::MIcombine(
    results = lapply(fitted$survey, `[[`, 'beta'),
    variances = lapply(fitted$survey, `[[`, 'U'), df.complete = Inf)
  b <- stats::coef(mi)
  Tmat <- stats::vcov(mi)
  stage2_p2_assert(identical(names(b), names(fitted$pooled$beta)) &&
                     stage2_p2_approx(unname(b), unname(fitted$pooled$beta)) &&
                     stage2_p2_approx(unname(Tmat), unname(fitted$pooled$T)),
                   'Independent mitools MIcombine full-covariance pooling differs.')
  list(estimate_match = TRUE, full_T_match = TRUE,
       max_T_abs_diff = max(abs(Tmat - fitted$pooled$T)))
}

# Explicit production entry point for LATER scripts: the caller must load the
# checksum-locked Script 07 bundle and use its extraction function. No ad hoc
# model-specific listwise deletion, hand-coded factors, or recalculated masks.
# Calling this helper is NOT part of Script 08's validation run.
stage2_p2_fit_approved_model <- function(bundle, extract_model_frame,
                                         model, domain, comparison = NULL,
                                         substantive_authorised = FALSE,
                                         independently_crosscheck = FALSE,
                                         validation_handoff = NULL) {
  stage2_p2_assert(isTRUE(substantive_authorised),
                   'Researcher has not yet authorised substantive regression models.')
  stage2_p2_assert(is.function(extract_model_frame),
                   'Pass Script 07 exact masked-frame extractor, not a custom sample filter.')
  # A simple TRUE flag is NOT adequate to rely on an unvalidated engine.
  # The later model runner must supply the saved PASS audit handoff AND obtain
  # a separate researcher authorisation (substantive_authorised=TRUE).
  stage2_p2_assert(is.list(validation_handoff) &&
                     identical(validation_handoff$script08_version,'v1.2') &&
                     identical(validation_handoff$status,
                               'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
                     identical(validation_handoff$substantive_models_authorised,FALSE) &&
                     identical(validation_handoff$demonstration_only,TRUE),
                   'A passed v1.2 Script 08 validated current-data handoff is mandatory before later models.')
  stage2_p2_assert(is.character(validation_handoff$script08_path) &&
                     length(validation_handoff$script08_path)==1L &&
                     file.exists(validation_handoff$script08_path) &&
                     identical(unname(tools::md5sum(validation_handoff$script08_path)),
                               validation_handoff$script08_source_md5),
                   'Script 08 engine code changed since its successful numerical validation.')
  stage2_p2_assert(identical(validation_handoff$canonical_data_md5,
                             bundle$specifications$source_rds_md5) &&
                     identical(validation_handoff$canonical_mapping_md5,
                               bundle$specifications$mapping_md5) &&
                     identical(validation_handoff$canonical_register_md5,
                               bundle$specifications$approval_register_md5),
                   'Validated engine and approved Script 07 source hashes disagree.')
  spec <- bundle$specifications$formulas[[model]]
  stage2_p2_assert(!is.null(spec) &&
                     !is.null(bundle$specifications$model_masks[[paste(model,domain,sep='__')]]),
                   'Not an approved Script 07 model/outcome combination.')
  if (!is.null(comparison)) {
    members <- bundle$specifications$comparison_groups[[comparison]]
    stage2_p2_assert(!is.null(members) && model %in% members,
                     'Model not permitted in requested matched-sample group.')
  }
  d <- extract_model_frame(bundle, model, domain, comparison=comparison)
  stage2_p2_assert_approved_frame(bundle,d,model,domain,comparison=comparison)
  stage2_p2_fit_ten_pvs(d, predictors=spec$source_variables, domain=domain,
                        purpose='substantive', substantive_authorised=TRUE,
                        independently_crosscheck=independently_crosscheck)
}

# Structural guard for comparisons of nested predictor blocks. This does NOT
# replace the later D1/df verification of publication-facing omnibus p-values.
stage2_p2_validate_nested_comparison <- function(bundle, small_model,
                                                 large_model, comparison) {
  a <- bundle$specifications$formulas[[small_model]]
  b <- bundle$specifications$formulas[[large_model]]
  members <- bundle$specifications$comparison_groups[[comparison]]
  stage2_p2_assert(!is.null(a) && !is.null(b) &&
                     !is.null(members) && all(c(small_model,large_model) %in% members),
                   'Models and comparison group are not approved together.')
  added <- setdiff(b$source_variables, a$source_variables)
  stage2_p2_assert(length(added)>0L &&
                     all(a$source_variables %in% b$source_variables),
                   'This is not a nested predictor comparison. C1 is NOT I1/O1 union.')
  list(small_model=small_model, large_model=large_model,
       comparison=comparison, added_predictors=added,
       pooled_joint_test_df_status='PENDING_FINITE_SAMPLE_VALIDATION')
}

# Known numerical fixture, independent of PISA data. Its cross-covariance is
# intentionally nonzero, so a diagonal-only pooling bug cannot pass.
stage2_p2_covariance_fixture <- function() {
  nm <- c('(Intercept)', 'escs', 'genderMale')
  Q <- rbind(c(10, 2, -1), c(11, 2.2, -0.9), c(9, 1.8, -1.2),
             c(10.5, 2.1, -1.1), c(9.5, 1.9, -1.0),
             c(10.2, 2.3, -0.8), c(9.8, 2.0, -1.15),
             c(10.7, 2.15, -0.95), c(9.3, 1.85, -1.05),
             c(10.1, 2.05, -1.25))
  colnames(Q) <- nm
  U <- matrix(c(4, .2, -.1, .2, 2, .15, -.1, .15, 1.5), 3L, 3L,
              dimnames = list(nm, nm))
  per <- lapply(seq_len(10L), function(i)
    list(beta = Q[i, ], U = U))
  a <- stage2_p2_pool_pvs(per)
  target <- U + 1.1 * stats::cov(Q)
  stage2_p2_assert(stage2_p2_approx(unname(a$T), unname(target)) &&
                     abs(a$T[1, 2]) > 0.05 &&
                     abs(a$T[2, 3]) > 0.01,
                   'Algebra fixture failed to pool off-diagonal covariance.')
  j <- stage2_p2_joint_wald_diagnostic(a, c('escs', 'genderMale'))
  stage2_p2_assert(is.finite(j$quadratic) && j$df_num == 2,
                   'Controlled joint Wald fixture failed.')
  # Wald invariant to nonsingular full-space reparameterisation.
  A <- matrix(c(1, 1, 0, 0, 2, 0, 0, 0, -1), 3, 3)
  q2 <- as.vector(A %*% a$beta)
  t2 <- A %*% a$T %*% t(A)
  z1 <- as.numeric(crossprod(a$beta, solve(a$T, a$beta)))
  z2 <- as.numeric(crossprod(q2, solve(t2, q2)))
  stage2_p2_assert(stage2_p2_approx(z1, z2),
                   'Wald quadratic is not invariant to nonsingular reparameterisation.')
  TRUE
}

# =============================================================================
# V2.4 HANDOFF: SOURCE INTEGRITY, MODEL ROLES, AND REBUILT ELIGIBILITY
# =============================================================================

stage2_p2_md5 <- function(path) {
  stage2_p2_assert(is.character(path) && length(path) == 1L &&
                     !is.na(path) && file.exists(path),
                   paste('Required source file does not exist:', path))
  ans <- unname(tools::md5sum(path))
  stage2_p2_assert(length(ans) == 1L && !is.na(ans),
                   paste('Cannot calculate MD5 for', path))
  as.character(ans)
}

# The canonical CSV has historically included carriage returns inside quoted
# descriptive cells. Normalise a COPY IN MEMORY, never the source file.
stage2_p2_read_csv <- function(path, mapping = FALSE) {
  stage2_p2_assert(file.exists(path), paste('Missing CSV:', path))
  if (isTRUE(mapping)) {
    n <- file.info(path)$size
    stage2_p2_assert(is.finite(n) && n > 0 && n < 1e8,
                     'Canonical mapping byte count is implausible.')
    bytes <- readBin(path, 'raw', n = as.integer(n))
    stage2_p2_assert(length(bytes) == n, 'Incomplete mapping CSV read.')
    txt <- rawToChar(bytes)
    Encoding(txt) <- 'UTF-8'
    stage2_p2_assert(isTRUE(validUTF8(txt)), 'Mapping must be valid UTF-8.')
    txt <- sub('^\ufeff', '', txt, useBytes = TRUE)
    txt <- gsub('\r\n', '\n', txt, fixed = TRUE, useBytes = TRUE)
    txt <- gsub('\r', ' ', txt, fixed = TRUE, useBytes = TRUE)
    result <- utils::read.csv(text = txt, check.names = FALSE,
                              stringsAsFactors = FALSE,
                              na.strings = character(), fill = FALSE)
  } else {
    result <- utils::read.csv(path, check.names = FALSE,
                              stringsAsFactors = FALSE, fileEncoding = 'UTF-8',
                              na.strings = character(), fill = FALSE)
  }
  names(result) <- sub('^\ufeff', '', names(result))
  stage2_p2_assert(!anyDuplicated(names(result)),
                   paste('Duplicate CSV column names:', path))
  result
}

stage2_p2_model_observed <- function(x) {
  if (is.numeric(x)) is.finite(x) else !is.na(x)
}

stage2_p2_design_eligibility <- function(dat, prepared, variables, domain) {
  needed <- c(variables, stage2_p2_pv_columns(domain), 'W_FSTUWT',
              stage2_p2_rep_columns())
  stage2_p2_assert(all(variables %in% names(prepared)) &&
                     all(setdiff(needed, variables) %in% names(dat)),
                   paste('Eligibility inputs missing:', domain))
  valid_pred <- Reduce('&', lapply(prepared[variables],
                                   stage2_p2_model_observed))
  valid_pv <- Reduce('&', lapply(dat[stage2_p2_pv_columns(domain)],
                                 function(x) is.numeric(x) & is.finite(x)))
  valid_w <- is.finite(dat$W_FSTUWT) & dat$W_FSTUWT > 0 &
    Reduce('&', lapply(dat[stage2_p2_rep_columns()],
                       function(x) is.numeric(x) & is.finite(x) & x >= 0))
  valid_pred & valid_pv & valid_w
}

# Reconstruct an already-approved mask from the exact source predictors and
# existing model-specific complete-case policy. No hidden na.omit or imputation.
stage2_p2_masks_for_catalogue <- function(dat, prepared, formulas, comparisons) {
  models <- list()
  for (model in names(formulas)) {
    spec <- formulas[[model]]
    vv <- spec$source_variables
    stage2_p2_assert(length(vv) > 0L && !anyDuplicated(vv) &&
                       all(vv %in% names(prepared)),
                     paste('Invalid archived source list for model', model))
    for (domain in spec$allowed_outcomes) {
      stage2_p2_assert(domain %in% c('MATH', 'READ', 'SCIE'),
                       paste('Unexpected outcome in model', model))
      k <- paste(model, domain, sep = '__')
      models[[k]] <- stage2_p2_design_eligibility(dat, prepared, vv, domain)
    }
  }
  common <- list()
  for (group in names(comparisons)) {
    members <- comparisons[[group]]
    stage2_p2_assert(length(members) > 1L &&
                       all(members %in% names(formulas)),
                     paste('Invalid archived comparison group:', group))
    allowed <- Reduce(intersect, lapply(members, function(z)
      formulas[[z]]$allowed_outcomes))
    for (domain in allowed) {
      keys <- paste(members, domain, sep = '__')
      stage2_p2_assert(all(keys %in% names(models)),
                       paste('Missing constituent masks:', group))
      common[[paste(group, domain, sep = '__')]] <- Reduce('&', models[keys])
    }
  }
  list(model = models, common = common)
}

stage2_p2_check_mask_list <- function(actual, expected, role) {
  stage2_p2_assert(is.list(actual) && is.list(expected) &&
                     setequal(names(actual), names(expected)),
                   paste(role, 'mask names do not match the archived catalogue.'))
  for (key in names(expected)) {
    a <- unname(actual[[key]])
    b <- unname(expected[[key]])
    stage2_p2_assert(is.logical(a) && is.logical(b) && !anyNA(a) &&
                       !anyNA(b) && identical(a, b),
                     paste(role, 'mask differs from independently reconstructed mask:', key))
  }
  invisible(TRUE)
}

stage2_p2_current_factor_checks <- function(dat) {
  expected <- list(
    scdv_school_type_public_private = list(
      levels = c('Private independent', 'Private government-dependent', 'Public'),
      ordered = FALSE),
    sc_math_classes_grouped_ability = list(
      levels = c('For all classes', 'For some classes', 'Not for any classes'),
      ordered = TRUE),
    sc_math_classes_mixed_ability = list(
      levels = c('For all classes', 'For some classes', 'Not for any classes'),
      ordered = TRUE)
  )
  for (nm in names(expected)) {
    x <- dat[[nm]]
    stage2_p2_assert(is.factor(x) &&
                       identical(levels(x), expected[[nm]]$levels) &&
                       identical(is.ordered(x), expected[[nm]]$ordered),
                     paste('Unverified v2.4 factor levels/class:', nm))
  }
  z <- dat[!duplicated(dat$school_id), , drop = FALSE]
  stage2_p2_assert(nrow(z) == 279L &&
                     identical(as.integer(table(z$scdv_school_type_public_private)),
                               c(12L, 27L, 240L)),
                   'Corrected school-type distribution is not 12/27/240 schools.')
  invisible(TRUE)
}

# The list is an EXPLICIT measurement-correction ALLOWLIST, not an invitation
# to accept arbitrary differences from the original approved v2.1 source.
# A different lineage must trigger a separate documented reconciliation.
stage2_p2_approved_v21_v24_differences <- function(old, current) {
  stage2_p2_assert(is.data.frame(old) && is.data.frame(current) &&
                     identical(names(old), names(current)) &&
                     identical(dim(old), dim(current)),
                   'v2.1/v2.4 columns, order or dimensions differ.')
  changed <- names(old)[!vapply(names(old), function(nm)
    identical(old[[nm]], current[[nm]]), logical(1))]
  allowed <- c('sc_external_eval_action_plan',
               'ic_interest_learn_digital_resources',
               'ic_interest_learn_programming',
               'sc_math_classes_grouped_ability',
               'sc_math_classes_mixed_ability',
               'scdv_school_type_public_private')
  stage2_p2_assert(setequal(changed, allowed),
                   paste('Unexplained dataset-lineage differences. Observed:',
                         paste(changed, collapse = ', '),
                         '; expected:', paste(allowed, collapse = ', ')))
  for (nm in c('sc_external_eval_action_plan',
               'sc_math_classes_grouped_ability',
               'sc_math_classes_mixed_ability',
               'scdv_school_type_public_private')) {
    stage2_p2_assert(identical(as.integer(old[[nm]]),
                               as.integer(current[[nm]])) &&
                       identical(is.na(old[[nm]]), is.na(current[[nm]])),
                     paste('Categorical source codes unexpectedly changed:', nm))
  }
  counts <- vapply(changed, function(nm) {
    a <- old[[nm]]
    b <- current[[nm]]
    sum((is.na(a) != is.na(b)) |
          (!is.na(a) & !is.na(b) & as.character(a) != as.character(b)))
  }, integer(1))
  data.frame(variable = changed,
             respondent_display_value_differences = as.integer(counts),
             old_class = vapply(old[changed], function(x)
               paste(class(x), collapse = ';'), character(1)),
             current_class = vapply(current[changed], function(x)
               paste(class(x), collapse = ';'), character(1)),
             old_n_missing = vapply(old[changed], function(x) sum(is.na(x)), integer(1)),
             current_n_missing = vapply(current[changed], function(x) sum(is.na(x)), integer(1)),
             modification_is_review_allowlisted = TRUE,
             stringsAsFactors = FALSE)
}

# Compute the rank, explicit treatment contrasts and support for EVERY model
# and domain (NOT an achievement regression). Preserve full-rank validation.
stage2_p2_matrix_audit <- function(formulas, masks, prepared, schools,
                                   min_school_category_n = 10L) {
  results <- list()
  for (key in names(masks)) {
    split_key <- strsplit(key, '__', fixed = TRUE)[[1L]]
    model <- split_key[1L]
    outcome <- split_key[2L]
    vv <- formulas[[model]]$source_variables
    m <- masks[[key]]
    stage2_p2_assert(is.logical(m) && length(m) == length(schools) &&
                       !anyNA(m), paste('Invalid model mask:', key))
    n <- sum(m)
    n_schools <- length(unique(as.character(schools[m])))
    stage2_p2_assert(n >= 100L && n_schools >= 30L,
                     paste('Insufficient model sample for', key))
    d <- as.data.frame(prepared[vv], check.names = FALSE)
    d <- d[m, , drop = FALSE]
    if (any(vapply(d, function(x) any(!stage2_p2_model_observed(x)), logical(1))))
      stop('Masked model frame retains unavailable predictor:', key, call. = FALSE)
    factors <- names(d)[vapply(d, is.factor, logical(1))]
    factor_support <- integer(0)
    for (nm in factors) {
      approved_reference <- levels(d[[nm]])[1L]
      d[[nm]] <- droplevels(d[[nm]])
      stage2_p2_assert(nlevels(d[[nm]]) >= 2L && !is.ordered(d[[nm]]) &&
                         identical(levels(d[[nm]])[1L], approved_reference),
                       paste('Invalid factor/reference on approved sample:', key, nm))
      counts <- vapply(levels(d[[nm]]), function(level)
        length(unique(as.character(schools[m])[as.character(d[[nm]]) == level])),
        integer(1))
      factor_support <- c(factor_support, counts)
    }
    contr <- lapply(d[factors], function(x)
      stats::contr.treatment(levels(x), base = 1L))
    X <- stats::model.matrix(stats::reformulate(vv), data = d,
                             contrasts.arg = contr)
    rank <- qr(X, tol = 1e-7)$rank
    stage2_p2_assert(rank == ncol(X) && all(is.finite(X)),
                     paste('Current/historical model matrix lacks full rank:', key))
    results[[key]] <- data.frame(
      scenario = model, outcome = outcome, n_students = n,
      n_schools = n_schools, matrix_columns = ncol(X), matrix_rank = rank,
      factor_min_category_schools = if(length(factor_support))
        min(factor_support) else NA_integer_,
      factor_category_support_flag = if(length(factor_support))
        any(factor_support < min_school_category_n) else FALSE,
      all_model_terms_estimable = TRUE, stringsAsFactors = FALSE)
  }
  do.call(rbind, results)
}

# Confirm every current candidate identifier exists in the corrected mapping,
# preserve the seven theoretical blocks, and carry forward explicit holds.
stage2_p2_working_register_audit <- function(working, mapping, dat, used) {
  expected <- c('cleaned_variable', 'approved_working_primary_block',
                'inferential_eligibility', 'classification_status')
  stage2_p2_assert(all(expected %in% names(working)) &&
                     nrow(working) == 274L &&
                     !anyDuplicated(working$cleaned_variable) &&
                     length(unique(working$approved_working_primary_block)) == 7L &&
                     identical(sort(as.integer(table(
                       working$approved_working_primary_block))),
                       sort(c(28L,12L,20L,5L,61L,26L,122L))) &&
                     'measurement_level' %in% names(working) &&
                     sum(working$measurement_level == 'Student level') == 139L &&
                     sum(working$measurement_level == 'School level') == 135L,
                   'Corrected 274-variable register/7-block structure has changed.')
  stage2_p2_assert(all(working$cleaned_variable %in% mapping$renamed_variable) &&
                     all(used %in% working$cleaned_variable),
                   'Approved model variables do not reconcile to the updated register.')
  held <- as.character(working$cleaned_variable[
    grepl('^HOLD', working$inferential_eligibility)])
  stage2_p2_assert(length(held) == 1L &&
                     identical(held, 'stdv_perseverance_agreement_self') &&
                     !held %in% names(dat) && !held %in% used,
                   'Perseverance-composite HOLD or presence has unexpectedly changed.')
  stage2_p2_assert(sum(working$cleaned_variable %in% names(dat)) == 273L,
                   'Expected exactly 273 candidate variables in v2.4.')
  conditional <- working$cleaned_variable[
    grepl('^CONDITIONAL', working$inferential_eligibility)]
  data.frame(metric = c('candidate_rows', 'seven_blocks',
                        'available_in_v24', 'held_and_not_modelled',
                        'conditional_register_candidates',
                        'model_variables_reconciled'),
             value = c(nrow(working),
                       length(unique(working$approved_working_primary_block)),
                       sum(working$cleaned_variable %in% names(dat)),
                       length(held), length(conditional), length(used)),
             stringsAsFactors = FALSE)
}

stage2_p2_reconcile_catalogue <- function(archived, prior, current,
                                          mapping, script07_environment) {
  stage2_p2_assert(is.list(archived) &&
                     archived$version %in% c('script07_v1_1', 'script07_v1_2') &&
                     identical(archived$no_regressions_fitted, TRUE) &&
                     identical(archived$final_inference_authorised, FALSE) &&
                     is.list(archived$formulas) &&
                     is.list(archived$model_masks) &&
                     is.list(archived$common_sample_masks) &&
                     is.list(archived$comparison_groups),
                   'Archived Script 07 handoff is not a validated pre-estimation catalogue.')
  stage2_p2_assert(length(archived$formulas) == 19L &&
                     length(archived$model_masks) == 53L &&
                     length(archived$common_sample_masks) == 46L &&
                     !anyDuplicated(names(archived$formulas)),
                   'Unexpected number of archived approved scenarios or masks.')
  stage2_p2_assert(identical(as.character(prior$student_id), archived$student_id) &&
                     identical(as.character(prior$school_id), archived$school_id) &&
                     identical(as.character(current$student_id), archived$student_id) &&
                     identical(as.character(current$school_id), archived$school_id),
                   'Historical/current student or school ordering differs from Script 07.')
  variables <- unique(unlist(lapply(archived$formulas,
                                    function(z) z$source_variables),
                             use.names = FALSE))
  stage2_p2_assert(length(variables) > 0L &&
                     all(variables %in% names(prior)) &&
                     all(variables %in% names(current)) &&
                     all(variables %in% mapping$renamed_variable),
                   'Historical approved model source variable absent from current data/mapping.')
  stage2_p2_assert(all(vapply(archived$formulas, function(z)
    all(z$source_variables %in% variables) &&
      !anyDuplicated(z$source_variables) &&
      all(z$allowed_outcomes %in% c('MATH','READ','SCIE')),
    logical(1))), 'Malformed historical approved source formulas.')
  
  old_preparation <- script07_environment$stage2_script07_prepare_analysis_view(
    prior, variables, mapping)
  new_preparation <- script07_environment$stage2_script07_prepare_analysis_view(
    current, variables, mapping)
  
  for (model in names(archived$formulas)) {
    vv <- archived$formulas[[model]]$source_variables
    rules_before <- unname(old_preparation$coding_table$coding_rule[
      match(vv, old_preparation$coding_table$variable)])
    rules_now <- unname(new_preparation$coding_table$coding_rule[
      match(vv, new_preparation$coding_table$variable)])
    recorded <- unname(archived$formulas[[model]]$term_rules)
    stage2_p2_assert(identical(rules_before, rules_now) &&
                       identical(rules_before, recorded),
                     paste('Archived G10 coding rules no longer agree:', model))
  }
  old_masks <- stage2_p2_masks_for_catalogue(
    prior, old_preparation$data, archived$formulas,
    archived$comparison_groups)
  stage2_p2_check_mask_list(archived$model_masks, old_masks$model,
                            'Historical v2.1 model')
  stage2_p2_check_mask_list(archived$common_sample_masks, old_masks$common,
                            'Historical v2.1 matched-comparison')
  new_masks <- stage2_p2_masks_for_catalogue(
    current, new_preparation$data, archived$formulas,
    archived$comparison_groups)
  old_model_audit <- stage2_p2_matrix_audit(
    archived$formulas, old_masks$model,
    old_preparation$data, prior$school_id)
  current_model_audit <- stage2_p2_matrix_audit(
    archived$formulas, new_masks$model,
    new_preparation$data, current$school_id)
  current_common_audit <- list()
  for (key in names(new_masks$common)) {
    group <- strsplit(key, '__', fixed = TRUE)[[1L]][1L]
    dom <- strsplit(key, '__', fixed = TRUE)[[1L]][2L]
    mask <- new_masks$common[[key]]
    for (model in archived$comparison_groups[[group]]) {
      z <- stage2_p2_matrix_audit(
        archived$formulas[model],
        setNames(list(mask), paste(model, dom, sep = '__')),
        new_preparation$data, current$school_id)
      z$comparison_group <- group
      current_common_audit[[length(current_common_audit) + 1L]] <- z
    }
  }
  matched_audit <- do.call(rbind, current_common_audit)
  stage2_p2_assert(nrow(matched_audit) == 104L,
                   'Unexpected matched-comparison model-matrix check count.')
  
  delta <- lapply(names(new_masks$model), function(key) {
    older <- old_masks$model[[key]]
    newer <- new_masks$model[[key]]
    data.frame(scenario_outcome = key,
               historical_n = sum(older), current_n = sum(newer),
               n_newly_eligible = sum(!older & newer),
               n_no_longer_eligible = sum(older & !newer),
               n_mask_changed = sum(xor(older, newer)),
               same_mask = identical(unname(older), unname(newer)),
               stringsAsFactors = FALSE)
  })
  delta_df <- do.call(rbind, delta)
  cmp_delta <- lapply(names(new_masks$common), function(key) {
    a <- old_masks$common[[key]]
    b <- new_masks$common[[key]]
    data.frame(comparison_outcome = key,
               historical_n = sum(a), current_n = sum(b),
               n_mask_changed = sum(xor(a, b)),
               same_mask = identical(unname(a), unname(b)),
               stringsAsFactors = FALSE)
  })
  cmp_delta_df <- do.call(rbind, cmp_delta)
  matrix_diff <- merge(old_model_audit, current_model_audit,
                       by = c('scenario','outcome'),
                       suffixes = c('_historical','_v24'), sort = FALSE)
  matrix_diff$n_columns_changed <-
    matrix_diff$matrix_columns_historical != matrix_diff$matrix_columns_v24
  matrix_diff$rank_changed <-
    matrix_diff$matrix_rank_historical != matrix_diff$matrix_rank_v24
  # A factor may retain its matrix rank while changing the interpretation of
  # dummy coefficients. Record any source-label changes in selected models.
  factors_changed <- c('sc_external_eval_action_plan',
                       'sc_math_classes_grouped_ability',
                       'sc_math_classes_mixed_ability',
                       'scdv_school_type_public_private')
  label_use <- lapply(names(archived$formulas), function(model) {
    found <- intersect(archived$formulas[[model]]$source_variables,
                       factors_changed)
    data.frame(model = model, changed_label_variables_used =
                 paste(found, collapse = ';'),
               n_changed_label_variables = length(found),
               interpretation_review_required = length(found) > 0L,
               stringsAsFactors = FALSE)
  })
  label_use <- do.call(rbind, label_use)
  
  saved <- archived
  saved$version <- 'script08_v1_2_v24_masks'
  saved$source_rds_path <- NA_character_ # Filled with canonical path in runner
  saved$source_rds_md5 <- NA_character_
  saved$mapping_md5 <- NA_character_
  saved$model_masks <- new_masks$model
  saved$common_sample_masks <- new_masks$common
  saved$masks_are_in_original_v21_row_order <- FALSE
  saved$masks_are_in_original_v24_row_order <- TRUE
  saved$historical_script07_version <- archived$version
  saved$historical_source_rds_md5 <- archived$source_rds_md5
  saved$historical_mapping_md5 <- archived$mapping_md5
  saved$historical_script07_masks_reconstructed <- TRUE
  saved$no_regressions_fitted <- TRUE
  saved$final_inference_authorised <- FALSE
  list(specifications = saved,
       prepared = new_preparation$data,
       coding_audit = new_preparation$coding_table,
       model_mask_delta = delta_df,
       matched_mask_delta = cmp_delta_df,
       matrix_comparison = matrix_diff,
       current_model_audit = current_model_audit,
       current_matched_audit = matched_audit,
       historical_label_change_use = label_use,
       variables = variables,
       any_mask_changed = any(delta_df$n_mask_changed > 0L) ||
         any(cmp_delta_df$n_mask_changed > 0L),
       any_matrix_structure_changed =
         any(matrix_diff$n_columns_changed | matrix_diff$rank_changed))
}

stage2_p2_make_bundle <- function(dat, reconciliation) {
  vars <- reconciliation$variables
  pvs <- unlist(lapply(c('MATH','READ','SCIE'),
                       stage2_p2_pv_columns), use.names = FALSE)
  core <- c('student_id','school_id','W_FSTUWT',
            stage2_p2_rep_columns(), pvs)
  stage2_p2_assert(all(core %in% names(dat)),
                   'v2.4 lacks required design/outcome variables.')
  frame <- cbind(dat[, core, drop = FALSE],
                 as.data.frame(reconciliation$prepared[vars],
                               check.names = FALSE, stringsAsFactors = FALSE))
  list(specifications = reconciliation$specifications,
       analysis_view = frame,
       coding_audit = reconciliation$coding_audit,
       regressions_authorised = FALSE)
}

# Downstream scripts MUST LOAD AND RECHECK the saved validation rather than
# attaching the historical Script 07 v2.1 mask file to current data.
stage2_p2_load_v24_validated_bundle <- function(validation_handoff_path) {
  stage2_p2_assert(file.exists(validation_handoff_path),
                   'Missing approved Script 08 v1.2 validation handoff.')
  h <- readRDS(validation_handoff_path)
  stage2_p2_assert(is.list(h) && identical(h$script08_version, 'v1.2') &&
                     identical(h$status, 'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
                     identical(h$demonstration_only, TRUE) &&
                     identical(h$substantive_models_authorised, FALSE),
                   'Script 08 handoff is not a passed numerical/compatibility audit.')
  protected <- c(current_rds = h$canonical_data_rds,
                 current_mapping = h$canonical_mapping,
                 decisions = h$canonical_specification_register,
                 script07 = h$script07_path,
                 script08 = h$script08_path,
                 catalog = h$current_mask_catalogue_path)
  hashes <- c(current_rds = h$canonical_data_md5,
              current_mapping = h$canonical_mapping_md5,
              decisions = h$canonical_register_md5,
              script07 = h$script07_source_md5,
              script08 = h$script08_source_md5,
              catalog = h$current_mask_catalogue_md5)
  stage2_p2_assert(all(vapply(protected, file.exists, logical(1))),
                   'Validated source/catalogue file no longer exists.')
  current_hash <- vapply(protected, stage2_p2_md5, character(1))
  stage2_p2_assert(identical(unname(current_hash), unname(hashes)),
                   'Current sources have changed since Script 08 validation.')
  if (!is.null(h$canonical_working_register) &&
      nzchar(h$canonical_working_register)) {
    stage2_p2_assert(identical(stage2_p2_md5(h$canonical_working_register),
                               h$canonical_working_register_md5),
                     'Updated 274-variable register changed since validation.')
  }
  specs <- readRDS(h$current_mask_catalogue_path)
  stage2_p2_assert(identical(specs$version, 'script08_v1_2_v24_masks') &&
                     identical(specs$source_rds_md5, h$canonical_data_md5) &&
                     identical(specs$mapping_md5, h$canonical_mapping_md5) &&
                     identical(specs$approval_register_md5, h$canonical_register_md5) &&
                     identical(specs$final_inference_authorised, FALSE),
                   'Rebuilt model catalogue provenance/approval is inconsistent.')
  dat <- readRDS(h$canonical_data_rds)
  mapping <- stage2_p2_read_csv(h$canonical_mapping, mapping = TRUE)
  s07 <- new.env(parent = globalenv())
  assign('RUN_SCRIPT07_AUTOMATICALLY', FALSE, envir = s07)
  sys.source(h$script07_path, envir = s07)
  used <- unique(unlist(lapply(specs$formulas,
                               function(z) z$source_variables), use.names = FALSE))
  prepared <- s07$stage2_script07_prepare_analysis_view(dat, used, mapping)
  rebuilt <- stage2_p2_masks_for_catalogue(dat, prepared$data,
                                           specs$formulas, specs$comparison_groups)
  stage2_p2_check_mask_list(specs$model_masks, rebuilt$model, 'Current v2.4 model')
  stage2_p2_check_mask_list(specs$common_sample_masks, rebuilt$common,
                            'Current v2.4 comparison')
  for (model in names(specs$formulas)) {
    vv <- specs$formulas[[model]]$source_variables
    stage2_p2_assert(identical(unname(specs$formulas[[model]]$term_rules),
                               unname(prepared$coding_table$coding_rule[
                                 match(vv, prepared$coding_table$variable)])),
                     paste('Rebuilt G10 coding rule differs:', model))
  }
  out <- list(specifications = specs,
              analysis_view = cbind(
                dat[, c('student_id','school_id','W_FSTUWT',
                        stage2_p2_rep_columns(),
                        unlist(lapply(c('MATH','READ','SCIE'),
                                      stage2_p2_pv_columns), use.names = FALSE)),
                    drop = FALSE],
                as.data.frame(prepared$data, check.names = FALSE,
                              stringsAsFactors = FALSE)),
              coding_audit = prepared$coding_table,
              regressions_authorised = FALSE)
  list(bundle = out, validation_handoff = h,
       extract_model_frame = s07$stage2_script07_extract_model_frame)
}

# =============================================================================
# SCRIPT 08 v1.2 READ-ONLY EXECUTION / VALIDATION RUNNER
# =============================================================================

run_stage2_script08 <- function(
    script07_path = NULL,
    script08_path = NULL,
    historical_script07_run =
      'output/private/inferential_modeling/2022/model_specification_implementation/run_20261114_095604_pid85127',
    historical_data_rds =
      'data/private/processed/2022/pisa2022_stage2_inferential_base_v2_1.rds',
    data_rds =
      'data/private/processed/2022/pisa2022_stage2_inferential_base_v2_4_measurement_corrected.rds',
    mapping_csv =
      'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    specification_csv =
      'data/private/metadata/2022/stage2_script06_specification_decisions.csv',
    candidate_decisions_csv =
      'data/private/metadata/2022/stage2_v2_script05_candidate_decisions.csv',
    working_blocks_csv =
      'data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    g04_run =
      'output/private/inferential_modeling/2022/g04_design_validation/run_20261114_083514_pid85127',
    output_root =
      'output/private/inferential_modeling/2022/design_based_regression_engine_validation',
    expected_historical_md5 = 'e091b85fba2b2962949f4538dc26d961',
    expected_current_md5 = '0bc0acaa5df72ef57b307727568261b2',
    expected_mapping_md5 = 'a824fcaca7c95a8b9a72fc7f77911c99',
    accept_changed_masks = FALSE,
    accept_changed_matrices = FALSE,
    researcher_approval_note = '') {
  # Acceptance switches NEVER change source data, coding or masks: they only
  # acknowledge documented differences after inspection of the relevant CSV.
  if (isTRUE(accept_changed_masks) || isTRUE(accept_changed_matrices))
    stage2_p2_assert(is.character(researcher_approval_note) &&
                       length(researcher_approval_note) == 1L &&
                       nchar(trimws(researcher_approval_note)) >= 25L,
                     'Any change approval requires a specific >=25-character research note.')
  run_name <- paste0('run_', format(Sys.time(), '%Y%m%d_%H%M%S'),
                     '_pid', Sys.getpid())
  out <- file.path(output_root, run_name)
  stage2_p2_assert(!dir.exists(out), 'A run directory unexpectedly exists.')
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  stage2_p2_assert(dir.exists(out), 'Cannot create output directory.')
  started <- Sys.time()
  checks <- list(); summaries <- list(); source_before <- NULL
  reconciliation <- NULL; remaining_note <- ''; run_error <- ''
  record <- function(name, condition, note = '') {
    checks[[length(checks) + 1L]] <<- data.frame(
      check = name, status = if(isTRUE(condition)) 'PASS' else 'FAIL',
      note = as.character(note), stringsAsFactors = FALSE)
    if (!isTRUE(condition))
      stop(paste('SCRIPT08 CONTROLLED STOP:', name, note), call. = FALSE)
    invisible(TRUE)
  }
  csv_out <- function(x, filename) {
    path <- file.path(out, filename)
    stage2_p2_assert(!file.exists(path), paste('Refusing overwrite:', path))
    utils::write.csv(x, path, row.names = FALSE, na = '', fileEncoding = 'UTF-8')
    invisible(path)
  }
  rds_out <- function(x, filename) {
    path <- file.path(out, filename)
    stage2_p2_assert(!file.exists(path), paste('Refusing overwrite:', path))
    saveRDS(x, path, version = 3)
    invisible(path)
  }
  locate_unique <- function(filename) {
    choices <- if (dir.exists('scripts'))
      list.files('scripts', recursive = TRUE, full.names = TRUE,
                 pattern = paste0('^', gsub('[.]', '[.]', filename), '$'))
    else character()
    stage2_p2_assert(length(choices) == 1L,
                     paste('Supply explicit path for', filename,
                           '; discovered', length(choices), 'copies.'))
    choices[[1L]]
  }
  success <- tryCatch({
    if (is.null(script07_path))
      script07_path <- locate_unique(
        '07_model_specification_implementation_pre_estimation_audit.R')
    if (is.null(script08_path))
      script08_path <- locate_unique(
        '08_design_based_regression_functions_validation.R')
    historical_catalogue <- file.path(
      historical_script07_run,
      '15_DESIGN_READY_MODEL_CATALOGUE_AND_SAMPLE_MASKS_NOT_ESTIMATES.rds')
    historical_manifest <- file.path(
      historical_script07_run, '16_SOURCE_MANIFEST_UNCHANGED.csv')
    g04_checks_path <- file.path(g04_run, 'G04_IMPLEMENTATION_CHECKS.csv')
    g04_numeric_path <- file.path(g04_run,
                                  'G04_MANUAL_VS_SURVEY_NUMERIC_COMPARISONS.csv')
    source_paths <- c(
      original_v21 = historical_data_rds,
      current_v24 = data_rds,
      current_mapping = mapping_csv,
      specification_decisions = specification_csv,
      candidate_decisions = candidate_decisions_csv,
      updated_working_blocks = working_blocks_csv,
      original_Script07_handoff = historical_catalogue,
      original_Script07_source_manifest = historical_manifest,
      Script07_source = script07_path,
      Script08_source = script08_path,
      G04_checks = g04_checks_path,
      G04_numeric = g04_numeric_path)
    record('all_required_sources_exist', all(file.exists(source_paths)),
           paste(names(source_paths)[!file.exists(source_paths)], collapse = '; '))
    record('survey_and_mitools_available',
           requireNamespace('survey', quietly = TRUE) &&
             requireNamespace('mitools', quietly = TRUE),
           'Install survey and mitools only in the local R environment if needed.')
    paths_before <- vapply(source_paths, normalizePath, character(1),
                           winslash = '/', mustWork = TRUE)
    hashes_before <- vapply(source_paths, stage2_p2_md5, character(1))
    source_before <- data.frame(role = names(source_paths),
                                original_path = unname(source_paths),
                                resolved_path_before = unname(paths_before),
                                md5_before = unname(hashes_before),
                                stringsAsFactors = FALSE)
    record('historical_v21_hash_locked',
           identical(hashes_before[['original_v21']], expected_historical_md5),
           paste('Observed:', hashes_before[['original_v21']]))
    record('corrected_v24_hash_locked',
           identical(hashes_before[['current_v24']], expected_current_md5),
           paste('Observed:', hashes_before[['current_v24']]))
    record('corrected_mapping_hash_locked',
           identical(hashes_before[['current_mapping']], expected_mapping_md5),
           paste('Observed:', hashes_before[['current_mapping']]))
    
    original <- readRDS(historical_data_rds)
    current <- readRDS(data_rds)
    record('both_branches_same_dimensions_and_columns',
           is.data.frame(original) && is.data.frame(current) &&
             identical(dim(original), c(8096L, 1099L)) &&
             identical(dim(current), c(8096L, 1099L)) &&
             identical(names(original), names(current)) &&
             !anyDuplicated(names(current)),
           'Expected 8096 x 1099, same variable order in both branches.')
    core <- c('student_id', 'school_id', 'W_FSTUWT',
              stage2_p2_rep_columns(),
              unlist(lapply(c('MATH', 'READ', 'SCIE'),
                            stage2_p2_pv_columns), use.names = FALSE))
    record('all_PISA_design_and_ID_fields_unchanged',
           all(core %in% names(original)) &&
             all(vapply(core, function(nm)
               identical(original[[nm]], current[[nm]]), logical(1))),
           '30 plausible values, W_FSTUWT, 80 Fay replicates and row IDs.')
    record('current_PISA_design_values_valid',
           !anyNA(current$student_id) && !anyDuplicated(current$student_id) &&
             length(unique(current$school_id)) == 279L &&
             all(vapply(current[stage2_p2_rep_columns()],
                        function(x) is.numeric(x) &&
                          all(is.finite(x) & x >= 0) && sum(x) > 0,
                        logical(1))) &&
             all(is.finite(current$W_FSTUWT) & current$W_FSTUWT > 0) &&
             all(vapply(current[unlist(lapply(c('MATH','READ','SCIE'),
                                              stage2_p2_pv_columns),
                                       use.names = FALSE)],
                        function(x) is.numeric(x) && all(is.finite(x)),
                        logical(1))),
           'No observed/PV scores substituted, and all weights are present.')
    stage2_p2_current_factor_checks(current)
    record('SCHLTYPE_SC187_v24_factor_corrections', TRUE,
           'Verified nominal school type and two ordered SC187 class groupings.')
    difference_audit <- stage2_p2_approved_v21_v24_differences(original, current)
    csv_out(difference_audit, '07_SOURCE_V21_TO_V24_APPROVED_CHANGES.csv')
    record('exact_six_variable_source_change_allowlist', TRUE,
           'No other measurement or design column has changed.')
    map <- stage2_p2_read_csv(mapping_csv, mapping = TRUE)
    record('updated_mapping_structure',
           nrow(map) == 1225L && ncol(map) == 42L &&
             all(c('original_variable_name', 'renamed_variable',
                   'cleaned_data_type', 'r_transformation_code',
                   'broad_learning_context') %in% names(map)) &&
             !anyDuplicated(map$renamed_variable),
           'Canonical 1225 x 42 mapping, unique cleaned names.')
    retained <- map[map$renamed_variable %in% names(current), , drop = FALSE]
    native_types <- vapply(retained$renamed_variable, function(nm) {
      x <- current[[nm]]
      if (is.ordered(x)) 'ORDERED_FACTOR'
      else if (is.factor(x)) 'FACTOR'
      else if (is.numeric(x)) 'NUM'
      else if (is.character(x)) 'CHAR'
      else 'UNSUPPORTED'
    }, character(1))
    class_alignment <- data.frame(
      renamed_variable = retained$renamed_variable,
      mapping_data_type = retained$cleaned_data_type,
      actual_v24_data_type = unname(native_types),
      class_matches = unname(as.character(retained$cleaned_data_type) == native_types),
      stringsAsFactors = FALSE)
    csv_out(class_alignment, '17_ALL_RETAINED_MAPPING_NATIVE_R_CLASS_ALIGNMENT.csv')
    record('all_1093_mapped_v24_R_classes_reconciled',
           nrow(class_alignment) == 1093L &&
             all(class_alignment$class_matches),
           paste('Mismatched variables:',
                 paste(class_alignment$renamed_variable[
                   !class_alignment$class_matches], collapse = '; ')))
    archive <- readRDS(historical_catalogue)
    record('historical_handoff_MD5_matches_v21',
           identical(archive$source_rds_md5, hashes_before[['original_v21']]) &&
             identical(archive$approval_register_md5,
                       hashes_before[['specification_decisions']]) &&
             identical(archive$mapping_md5,
                       'd07f8c2c936de3714bc381f1723be587'),
           'Historical v2.1 MD5 and old mapping remain historical evidence.')
    decisions <- stage2_p2_read_csv(specification_csv)
    record('researcher_G01_to_G16_approvals_preserved',
           nrow(decisions) == 16L &&
             all(c('decision_id','researcher_status',
                   'researcher_decision_override') %in% names(decisions)) &&
             setequal(decisions$decision_id, sprintf('G%02d',1:16)) &&
             all(decisions$researcher_status == 'APPROVED') &&
             grepl('CONDITIONAL',
                   decisions$researcher_decision_override[
                     match('G16', decisions$decision_id)], ignore.case = TRUE),
           'No change in G01–G16 approval policy.')
    cand <- stage2_p2_read_csv(candidate_decisions_csv)
    record('Script05_candidate_decisions_preserved',
           nrow(cand) == 274L &&
             all(c('cleaned_variable','reviewer_decision') %in% names(cand)) &&
             !anyDuplicated(cand$cleaned_variable),
           'The updated 274-variable inventory does not replace Script 05 decisions.')
    prev_manifest <- stage2_p2_read_csv(historical_manifest)
    record('historical_approved_candidate_registry_unchanged',
           all(c('role','md5_at_end','unchanged') %in% names(prev_manifest)) &&
             'candidate_decisions' %in% prev_manifest$role &&
             all(prev_manifest$unchanged == TRUE |
                   as.character(prev_manifest$unchanged) == 'TRUE') &&
             identical(as.character(prev_manifest$md5_at_end[
               match('candidate_decisions', prev_manifest$role)]),
               hashes_before[['candidate_decisions']]),
           'Candidate decision register must match Script 07 source evidence.')
    gcheck <- stage2_p2_read_csv(g04_checks_path)
    gnum <- stage2_p2_read_csv(g04_numeric_path)
    record('G04_86_PASSED_and_90_numeric_rows',
           nrow(gcheck) == 86L && all(gcheck$status == 'PASS') &&
             nrow(gnum) == 90L,
           'Independent BRR-Fay and ten-PV benchmark evidence.')
    cols <- c('manual_estimate','survey_estimate',
              'manual_sampling_variance','survey_sampling_variance')
    record('G04_numeric_schema_and_actual_agreement',
           all(c(cols,'domain','plausible_value') %in% names(gnum)) &&
             setequal(unique(gnum$domain), c('MATH','READ','SCIE')) &&
             all(vapply(cols, function(k)
               is.numeric(gnum[[k]]) && all(is.finite(gnum[[k]])),
               logical(1))) &&
             all(abs(gnum$manual_estimate - gnum$survey_estimate) <=
                   1e-7 * pmax(1, abs(gnum$survey_estimate))) &&
             all(abs(gnum$manual_sampling_variance -
                       gnum$survey_sampling_variance) <=
                   1e-7 * pmax(1, abs(gnum$survey_sampling_variance))) &&
             all(vapply(split(gnum, gnum$domain), function(z)
               nrow(z) == 30L &&
                 identical(sort(unique(z$plausible_value)), 1:10),
               logical(1))),
           'Numerical values checked; not just source file existence.')
    record('nonzero_cross_covariance_and_Wald_fixture',
           stage2_p2_covariance_fixture(),
           'Multivariate PV pooling and Wald invariance fixture.')
    
    # SOURCE revised Script 07 functions WITHOUT executing its historical runner.
    s07 <- new.env(parent = globalenv())
    assign('RUN_SCRIPT07_AUTOMATICALLY', FALSE, envir = s07)
    source_header <- readLines(script07_path, n = 4L, warn = FALSE)
    record('Script07_current_source_is_v1_2',
           any(grepl('SCRIPT 07 (v1.2', source_header, fixed = TRUE)),
           'Use the current 15 November Script 07 v1.2, not an older draft.')
    sys.source(script07_path, envir = s07)
    record('Script07_current_coding_and_extractor_available',
           is.function(s07$stage2_script07_prepare_analysis_view) &&
             is.function(s07$stage2_script07_extract_model_frame) &&
             is.function(s07$stage2_script07_source_masks),
           'Reuse Script 07 coding only; no archived v2.1 loader or rerun.')
    reconciliation <- stage2_p2_reconcile_catalogue(
      archive, original, current, map, s07)
    record('historical_53_and_46_masks_independently_rebuilt', TRUE,
           'Every archived v2.1 mask matched independent reconstruction.')
    record('current_53_model_and_104_matched_matrices_full_rank', TRUE,
           'All 53 current model/outcome matrices and 104 matched matrices.')
    used <- reconciliation$variables
    held <- cand$cleaned_variable[cand$reviewer_decision == 'hold_pending_review']
    record('Script05_held_terms_not_in_archived_models',
           !any(used %in% held),
           paste('Held used:', paste(intersect(held, used), collapse = ', ')))
    primary_models <- c('B1_background_school_scale', 'I1_in_school_core',
                        'O1_out_of_school_core', 'C1_combined_ict_core')
    stage2_p2_assert(all(primary_models %in% names(archive$formulas)),
                     'Expected four primary source scenarios not found.')
    primary_terms <- unique(unlist(lapply(archive$formulas[primary_models],
                                          function(z) z$source_variables),
                                   use.names = FALSE))
    record('held_ST261_not_reintroduced_in_primary_models',
           !any(grepl('^st_reason_school_missed_', primary_terms)),
           'Questionnaire-routing anomaly remains conditionally held from primary models.')
    working <- stage2_p2_read_csv(working_blocks_csv)
    work_status <- stage2_p2_working_register_audit(working, map, current, used)
    csv_out(work_status, '12_274_CANDIDATE_REGISTER_ALIGNMENT.csv')
    record('updated_274_register_and_hold_reconciled', TRUE,
           'Original 7 working blocks unchanged; held composite not included.')
    for (nm in used) {
      type <- map$cleaned_data_type[match(nm, map$renamed_variable)]
      x <- current[[nm]]
      expected <- if (is.ordered(x)) 'ORDERED_FACTOR' else
        if (is.factor(x)) 'FACTOR' else
          if (is.numeric(x)) 'NUM' else
            if (is.character(x)) 'CHAR' else 'UNSUPPORTED'
      record(paste0('mapping_native_class_', nm),
             identical(as.character(type), expected),
             paste('RDS class:', expected, '; mapping class:', type))
    }
    csv_out(reconciliation$model_mask_delta,
            '08_MODEL_SPECIFIC_MASK_V21_V24_DIFFERENCES.csv')
    csv_out(reconciliation$matched_mask_delta,
            '09_MATCHED_SAMPLE_MASK_V21_V24_DIFFERENCES.csv')
    csv_out(reconciliation$matrix_comparison,
            '10_ALL_53_MODEL_MATRIX_COMPARISONS.csv')
    csv_out(reconciliation$current_matched_audit,
            '11_ALL_104_MATCHED_SAMPLE_MATRIX_CHECKS.csv')
    csv_out(reconciliation$historical_label_change_use,
            '16_MODEL_FACTOR_LABEL_INTERPRETATION_AUDIT.csv')
    record('all_53_model_masks_rebuilt_on_current_v24',
           nrow(reconciliation$model_mask_delta) == 53L &&
             all(reconciliation$current_model_audit$all_model_terms_estimable),
           paste('Changed model masks:',
                 sum(reconciliation$model_mask_delta$n_mask_changed > 0L)))
    record('all_46_comparison_masks_rebuilt_on_current_v24',
           nrow(reconciliation$matched_mask_delta) == 46L,
           paste('Changed comparison masks:',
                 sum(reconciliation$matched_mask_delta$n_mask_changed > 0L)))
    factor_flags <- reconciliation$current_model_audit
    if (any(factor_flags$factor_category_support_flag)) {
      # This is a modelling review gate rather than a licence to collapse levels.
      remaining_note <- paste('Current factor support flagged in',
                              sum(factor_flags$factor_category_support_flag),
                              'model/outcome combinations.')
    }
    spec <- reconciliation$specifications
    spec$source_rds_path <- data_rds
    spec$source_rds_md5 <- hashes_before[['current_v24']]
    spec$mapping_md5 <- hashes_before[['current_mapping']]
    spec$approval_register_md5 <- hashes_before[['specification_decisions']]
    reconciliation$specifications <- spec
    bundle <- stage2_p2_make_bundle(current, reconciliation)
    
    # Demonstration uses a four-predictor subset, NOT the approved O1 equation.
    # Rows and factor coding come from the CURRENT rebuilt O1 mask in v2.4.
    demo <- c('stdv_escs_index', 'st_student_gender', 'scdv_school_size',
              'st_digital_learning_weekend_hours')
    record('demonstration_terms_are_subsets_of_approved_O1',
           all(demo %in%
                 spec$formulas[['O1_out_of_school_core']]$source_variables),
           'The demonstration is a deliberately reduced O1 subset, not the O1 equation.')
    for (domain in c('MATH','READ','SCIE')) {
      frame <- s07$stage2_script07_extract_model_frame(
        bundle, 'O1_out_of_school_core', domain)
      stage2_p2_assert_approved_frame(bundle, frame,
                                      'O1_out_of_school_core', domain)
      pf <- stage2_p2_preflight(frame, demo, domain)
      record(paste0(domain, '_reconstructed_O1_sample_locked'),
             pf$n == sum(spec$model_masks[[paste('O1_out_of_school_core',
                                                 domain, sep = '__')]]),
             paste('Students:', pf$n, '; schools:', pf$schools))
      factor <- frame[['st_digital_learning_weekend_hours']]
      record(paste0(domain, '_weekend_nine_level_nominal'),
             is.factor(factor) && !is.ordered(factor) &&
               nlevels(factor) == 9L && identical(levels(factor)[1L], 'None') &&
               length(stage2_p2_term_coefficient_names(
                 pf, 'st_digital_learning_weekend_hours')) == 8L,
             'Eight treatment contrasts, explicit reference None.')
      if (domain == 'MATH') {
        neg <- stage2_p2_negative_preflight_tests(frame, demo, domain)
        csv_out(neg, '13_NEGATIVE_CONTROL_TESTS.csv')
        record('four_fail_closed_negative_controls',
               nrow(neg) == 4L &&
                 all(neg$status == 'PASS_EXPECTED_REJECTION'),
               'Missing PV, weight, predictor and replicate cannot pass.')
      }
      fitted <- stage2_p2_fit_ten_pvs(
        frame, demo, domain, purpose = 'validation',
        independently_crosscheck = TRUE)
      record(paste0(domain, '_80_replicate_full_covariance'),
             nrow(fitted$comparisons) == 10L &&
               all(fitted$comparisons$beta_match) &&
               all(fitted$comparisons$full_covariance_match),
             'Every PV coefficient and every entry of its covariance matrix.')
      mi <- stage2_p2_mitools_crosscheck(fitted)
      record(paste0(domain, '_all_PVs_pooled_against_mitools'),
             mi$estimate_match && mi$full_T_match,
             'Entire pooled coefficient covariance, not just diagonal SEs.')
      terms <- stage2_p2_term_coefficient_names(
        pf, 'st_digital_learning_weekend_hours')
      w1 <- stage2_p2_joint_wald_diagnostic(fitted$pooled, terms)
      w2 <- stage2_p2_joint_wald_diagnostic(fitted$independent_pool, terms)
      record(paste0(domain, '_8df_Wald_quadratic_agreement'),
             w1$df_num == 8L &&
               stage2_p2_approx(w1$quadratic, w2$quadratic),
             'Algebra checked; publication joint-test denominator df unresolved.')
      coeff <- stage2_p2_coefficient_inference(
        fitted$pooled, df_complete = Inf)
      record(paste0(domain, '_diagnostic_coefficient_probabilities_finite'),
             all(is.finite(coeff$p_unadjusted) &
                   coeff$p_unadjusted >= 0 & coeff$p_unadjusted <= 1),
             'Large-sample Rubin df diagnostic, not chosen for publication.')
      summaries[[domain]] <- data.frame(
        domain = domain, demonstration_not_a_substantive_model = TRUE,
        sample_from_current_v24_O1_mask = TRUE,
        n_students = pf$n, n_schools = pf$schools,
        plausible_values = 10L, fay_replicates = 80L,
        fay_coefficient = 0.5, model_matrix_columns = ncol(pf$x),
        nominal_weekend_factor_df = 8L,
        max_beta_abs_diff = max(fitted$comparisons$max_beta_abs_diff),
        max_full_covariance_abs_diff = max(fitted$comparisons$max_covariance_abs_diff),
        max_pooled_covariance_abs_diff = max(abs(
          fitted$pooled$T - fitted$independent_pool$T)),
        max_mitools_covariance_abs_diff = mi$max_T_abs_diff,
        no_estimates_exported = TRUE, stringsAsFactors = FALSE)
      rm(frame, pf, fitted, mi, w1, w2, coeff)
      gc(verbose = FALSE)
    }
    record('three_domains_10_PVs_each_demonstration_completed',
           length(summaries) == 3L,
           'All coefficient point estimates kept in memory only.')
    csv_out(do.call(rbind, summaries),
            '02_THREE_DOMAIN_FULL_COVARIANCE_NUMERIC_SUMMARY.csv')
    
    # End-to-end source immutability checks. Inputs are always read-only.
    paths_after <- vapply(source_paths, function(x)
      if(file.exists(x)) normalizePath(x, winslash = '/', mustWork = TRUE)
      else NA_character_, character(1))
    hashes_after <- vapply(source_paths, function(x)
      if(file.exists(x)) stage2_p2_md5(x) else NA_character_, character(1))
    source_before$resolved_path_after <- unname(paths_after)
    source_before$md5_after <- unname(hashes_after)
    source_before$unchanged <-
      source_before$resolved_path_before == source_before$resolved_path_after &
      source_before$md5_before == source_before$md5_after
    csv_out(source_before, '03_READ_ONLY_SOURCE_MANIFEST.csv')
    record('all_original_sources_unchanged_after_validation',
           all(source_before$unchanged),
           'Both RDSs, mapping, registers, scripts, archived handoff and G04.')
    
    has_mask_change <- isTRUE(reconciliation$any_mask_changed)
    has_matrix_change <- isTRUE(reconciliation$any_matrix_structure_changed)
    mask_review_passed <- !has_mask_change || isTRUE(accept_changed_masks)
    matrix_review_passed <- !has_matrix_change ||
      isTRUE(accept_changed_matrices)
    record('current_masks_reconstructed_without_using_archived_rows', TRUE,
           'Rebuilt from corrected v2.4 and Script 07 G10 rules.')
    
    # A run may pass the numerical checks yet still require researcher review
    # of changed model membership. In that case it does NOT export a passing
    # handoff. The audit CSVs are intentionally saved for examination.
    is_approved_for_handoff <- mask_review_passed && matrix_review_passed &&
      !any(factor_flags$factor_category_support_flag)
    if (is_approved_for_handoff) {
      catalogue_path <- rds_out(
        spec, '05_CURRENT_V24_VALIDATED_CATALOGUE_AND_MASKS_NOT_ESTIMATES.rds')
      validation_handoff <- list(
        script08_version = 'v1.2',
        status = 'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY',
        demonstration_only = TRUE,
        substantive_models_authorised = FALSE,
        current_mask_catalogue_path = catalogue_path,
        current_mask_catalogue_md5 = stage2_p2_md5(catalogue_path),
        script07_path = script07_path,
        script07_source_md5 = hashes_before[['Script07_source']],
        script08_path = script08_path,
        script08_source_md5 = hashes_before[['Script08_source']],
        historical_script07_run = historical_script07_run,
        historical_source_rds = historical_data_rds,
        historical_source_rds_md5 = hashes_before[['original_v21']],
        canonical_data_rds = data_rds,
        canonical_data_md5 = hashes_before[['current_v24']],
        canonical_mapping = mapping_csv,
        canonical_mapping_md5 = hashes_before[['current_mapping']],
        canonical_specification_register = specification_csv,
        canonical_register_md5 = hashes_before[['specification_decisions']],
        canonical_working_register = working_blocks_csv,
        canonical_working_register_md5 =
          hashes_before[['updated_working_blocks']],
        G04_reference = g04_run,
        masks_different_from_v21 = has_mask_change,
        matrix_structure_different_from_v21 = has_matrix_change,
        researcher_acknowledged_differences = isTRUE(accept_changed_masks) ||
          isTRUE(accept_changed_matrices),
        researcher_approval_note = researcher_approval_note,
        validity_limit = paste(
          'Numerical covariance and current-sample specification checks only.',
          'No substantive, HLM, interaction, finite-df joint or causal inference'))
      handoff_path <- rds_out(validation_handoff,
                              '06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds')
      reloaded <- stage2_p2_load_v24_validated_bundle(handoff_path)
      record('v24_saved_handoff_readback_and_53_mask_reconstruction',
             is.list(reloaded$bundle) &&
               identical(reloaded$bundle$specifications$source_rds_md5,
                         hashes_before[['current_v24']]) &&
               identical(reloaded$bundle$regressions_authorised, FALSE),
             'Saved handoff/source hashes reverified; current mask catalogue rebuilt.')
      rm(reloaded)
      record('v24_new_engine_handoff_exported', TRUE,
             'No historical Script 07 audit files overwritten.')
      'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY'
    } else {
      remaining_note <- paste(trimws(remaining_note),
                              if (!mask_review_passed)
                                'Model eligibility changed: inspect mask-delta files and provide explicit approval.'
                              else '',
                              if (!matrix_review_passed)
                                'Model-matrix structure changed: inspect full matrix comparison and approve.'
                              else '',
                              if (any(factor_flags$factor_category_support_flag))
                                'Sparse factor support requires model-specific researcher decision.'
                              else '')
      'PASS_NUMERICAL_ENGINE_ONLY_CURRENT_MODEL_HANDOFF_REQUIRES_REVIEW'
    }
  }, error = function(e) {
    run_error <<- conditionMessage(e)
    'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'
  })
  
  # On early failure, preserve a source manifest whenever pre-run hashes exist.
  # Successful runs already wrote a complete before/after immutable manifest.
  if (!is.null(source_before) &&
      !file.exists(file.path(out, '03_READ_ONLY_SOURCE_MANIFEST.csv'))) {
    paths <- source_before$original_path
    present <- file.exists(paths)
    source_before$resolved_path_after <- vapply(paths, function(f)
      if (file.exists(f)) normalizePath(f, winslash='/', mustWork=TRUE)
      else NA_character_, character(1))
    source_before$md5_after <- vapply(paths, function(f)
      if (file.exists(f)) stage2_p2_md5(f) else NA_character_, character(1))
    source_before$unchanged <- present &
      source_before$resolved_path_before == source_before$resolved_path_after &
      source_before$md5_before == source_before$md5_after
    csv_out(source_before, '03_READ_ONLY_SOURCE_MANIFEST.csv')
  }
  check_df <- if (length(checks)) do.call(rbind, checks) else
    data.frame(check = character(), status = character(), note = character(),
               stringsAsFactors = FALSE)
  if (identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF') &&
      !any(check_df$status == 'FAIL')) {
    check_df <- rbind(check_df,
                      data.frame(check = 'UNCAUGHT_VALIDATION_EXCEPTION',
                                 status = 'FAIL', note = run_error,
                                 stringsAsFactors = FALSE))
  }
  csv_out(check_df, '01_SCRIPT08_IMPLEMENTATION_CHECKS.csv')
  gates <- data.frame(
    gate = c('V24_source_lineage_six_approved_changes_only',
             'Script07_historical_model_and_comparison_masks_reproduced',
             'V24_current_model_and_comparison_masks_independently_rebuilt',
             'V24_all_model_and_matched_matrix_structures_validated',
             'V24_mask_changes_researcher_accepted_if_any',
             'G04_external_Fay_BRR_benchmark',
             'Script08_full_coefficient_covariance_and_ten_PV_pooling',
             'Publication_complete_data_df_and_joint_D1_tests',
             'Moderation_and_multiplicity_decisions',
             'Multilevel_two_level_weighting_centreing_and_ICCs',
             'Source_extreme_and_measurement_alternative_sensitivities',
             'Substantive_survey_weighted_achievement_regressions'),
    status = c(
      if (!identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'))
        'CHECKED' else 'NOT_CONFIRMED',
      if (!identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'))
        'CHECKED' else 'NOT_CONFIRMED',
      if (!identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'))
        'CHECKED' else 'NOT_CONFIRMED',
      if (!identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'))
        'CHECKED' else 'NOT_CONFIRMED',
      if (identical(success, 'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY'))
        'PASS_OR_NOT_APPLICABLE' else 'REQUIRES_REVIEW_OR_FAILURE',
      'PRIOR_NUMERICAL_BENCHMARK',
      if (identical(success, 'FAIL_OR_INCOMPLETE_DO_NOT_USE_HANDOFF'))
        'NOT_VALIDATED' else 'NUMERIC_VALIDATION_ONLY',
      'PENDING_SEPARATE_FINITE_DF_VALIDATION',
      'PENDING_SEPARATE_MODERATION_SPECIFICATION',
      'PENDING_SEPARATE_HLM_SPECIFICATION',
      'PRESPECIFIED_FOR_LATER_MODELS',
      'NOT_AUTHORISED_BY_SCRIPT08'), stringsAsFactors = FALSE)
  csv_out(gates, '04_NEXT_STAGE_INFERENTIAL_GATES.csv')
  elapsed <- round(as.numeric(difftime(Sys.time(), started,
                                       units = 'secs')), 1)
  writeLines(c(
    'PISA THAILAND SCRIPT 08 v1.2: V24 HANDOFF AND NUMERICAL ENGINE AUDIT',
    paste('STATUS:', success),
    paste('DIRECTORY:', normalizePath(out, winslash = '/', mustWork = TRUE)),
    paste('PASSED:', sum(check_df$status == 'PASS'),
          'FAILED:', sum(check_df$status == 'FAIL')),
    paste('NUMERIC DOMAINS:', length(summaries)),
    '53 approved model/outcome masks and 46 matched-comparison masks are rebuilt.',
    '104 matched-sample matrix checks; no source or canonical metadata edits.',
    'Survey methods: 10 PVs/domain, 80 BRR-Fay (rho=.5), scale=.05, full p-by-p covariance.',
    'No substantive model estimates exported. No PISA achievement conclusion authorised.',
    'Not tested: final small-df multi-parameter pooling, HLM, moderation, multiplicity.',
    if(nzchar(remaining_note)) paste('OPEN REVIEW:', remaining_note) else
      'OPEN REVIEW: publication degrees-of-freedom and downstream model-specific gates.',
    if(nzchar(run_error)) paste('ERROR:', run_error) else 'ERROR: none',
    paste('SECONDS:', elapsed)
  ), file.path(out, '14_RUN_SUMMARY_AND_LIMITATIONS.txt'), useBytes = TRUE)
  writeLines(capture.output(utils::sessionInfo()),
             file.path(out, '15_R_SESSION_INFO.txt'), useBytes = TRUE)
  cat('SCRIPT 08 v1.2:', success, '\n',
      'Output directory:', out, '\n',
      'PASS checks:', sum(check_df$status == 'PASS'), '\n',
      'FAIL checks:', sum(check_df$status == 'FAIL'), '\n', sep = ' ')
  if (!identical(success, 'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY')) {
    stop('Script 08 did not authorise a current-data handoff. Review: ', out,
         call. = FALSE)
  }
  invisible(list(status = success, output_dir = out, checks = check_df,
                 gates = gates,
                 demonstration_summary = do.call(rbind, summaries)))
}

# Definition-only sourcing requires RUN_SCRIPT08_AUTOMATICALLY <- FALSE.
if (!exists('RUN_SCRIPT08_AUTOMATICALLY', inherits = FALSE) ||
    isTRUE(RUN_SCRIPT08_AUTOMATICALLY)) {
  script08_results <- run_stage2_script08()
}
