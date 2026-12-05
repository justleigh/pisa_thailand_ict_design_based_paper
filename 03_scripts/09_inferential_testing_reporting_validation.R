# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 09 v1.2 (19 NOVEMBER 2026)
# PUBLICATION-LEVEL INFERENTIAL TESTING AND REPORTING RULES: VALIDATION ONLY
# =============================================================================
# Lineage: researcher-approved G01-G16 / Script 07 historical model catalogue;
# independently rebuilt v2.4 masks and validated BRR-Fay / 10-PV engine from
# the accepted Script 08 v1.2 execution (83/83 PASS, 0 FAIL).
#
# Scope: (1) read-back and source-lock the accepted Script 08 v1.2 handoff;
# (2) revalidate all 53 model/outcome structures and 46 comparison masks;
# (3) derive prespecified primary 48 + secondary nine hypothesis inventories;
# (4) independently validate Barnard-Rubin coefficient and D1/Reiter joint
# inference on ARTIFICIAL parameters, and BH/BY within complete families;
# (5) independently test production-facing D1, hypothesis-to-pipeline integration,
#     and exact 48/9 family membership with synthetic ten-PV parameter arrays;
# (6) document the provisional complete-data-df policy and export only an
#     all-source-locked, final-readback-verified VALIDATION-ONLY handoff.
#
# NO achievement regression is fitted here. NO substantive coefficient, p-value,
# causal effect or adjusted association is estimated or exported. All real
# PISA observations are read solely for model/design structure and eligibility.
# No file under data/private or previous run directory is overwritten.
#
# Requires survey, mitml; requires the unmodified accepted Script 08 v1.2 source.
# Primary 48 and secondary nine families stay FIXED; p-values derived only from
# artificial coefficient arrays. Final publication df requires researcher signoff.
# Any failed final handoff readback removes the candidate handoff before exit.
# From PhD repository root, open in RStudio and click Source (entire file).
# For definition-only sourcing: RUN_SCRIPT09_AUTOMATICALLY <- FALSE.
# =============================================================================

s09_stopif <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
  invisible(TRUE)
}

s09_close <- function(x, y, tolerance = 1e-8) {
  is.numeric(x) && is.numeric(y) && length(x) == length(y) &&
    all(is.finite(x)) && all(is.finite(y)) &&
    isTRUE(all.equal(unname(as.numeric(x)), unname(as.numeric(y)),
                     tolerance = tolerance, check.attributes = FALSE))
}

s09_readonly_md5 <- function(path) {
  s09_stopif(length(path) == 1L && is.character(path) &&
               !is.na(path) && file.exists(path),
             paste('Required protected file missing:', paste(path, collapse = '')))
  unname(tools::md5sum(path))
}

s09_path <- function(prefix, name) file.path(prefix, name)

s09_manual_fdr <- function(p, method = c('BH', 'BY')) {
  method <- match.arg(method)
  s09_stopif(is.numeric(p) && length(p) > 0L &&
               all(is.finite(p)) && all(p >= 0 & p <= 1),
             'FDR input contains invalid p-values.')
  n <- length(p)
  factor <- if (method == 'BY') sum(1 / seq_len(n)) else 1
  o <- order(p)
  sorted <- p[o]
  fixed <- pmin(1, rev(cummin(rev(sorted * n * factor / seq_len(n)))))
  result <- numeric(n)
  result[o] <- fixed
  result
}

s09_adjust_complete_family <- function(inventory, results, id_cols,
                                       family_name) {
  s09_stopif(is.data.frame(inventory) && is.data.frame(results) &&
               all(id_cols %in% names(inventory)) &&
               all(id_cols %in% names(results)) &&
               'p_unadjusted' %in% names(results),
             'Hypothesis-family reporting schema mismatch.')
  s09_stopif(is.character(family_name) && length(family_name)==1L &&
               !is.na(family_name) && nzchar(family_name) &&
               'family' %in% names(inventory) &&
               all(as.character(inventory$family)==family_name),
             'Requested FDR family does not match the approved inventory family.')
  key <- function(z) do.call(paste, c(z[id_cols], sep = '||'))
  a <- key(inventory)
  b <- key(results)
  s09_stopif(!anyNA(inventory[id_cols]) && !anyNA(results[id_cols]) &&
               !anyDuplicated(a) && !anyDuplicated(b),
             'Missing/duplicated hypothesis identifiers.')
  s09_stopif(length(a) == length(b) && setequal(a, b),
             'Missing or unexpected hypotheses: prespecified family cannot be changed.')
  p <- results$p_unadjusted[match(a, b)]
  s09_stopif(is.numeric(p) && all(is.finite(p)) && all(p >= 0 & p <= 1),
             'Invalid or missing hypothesis p-values.')
  out <- inventory
  out$family <- family_name
  out$p_unadjusted <- p
  out$p_BH <- stats::p.adjust(p, method = 'BH')
  out$p_BY <- stats::p.adjust(p, method = 'BY')
  out$BH_q005 <- out$p_BH <= 0.05
  out$BY_q005 <- out$p_BY <= 0.05
  out
}

s09_expect_rejection <- function(expr) {
  inherits(tryCatch(force(expr), error = function(e) e), 'error')
}

# For k constrained coefficients from m plausible values, D1's ARIV uses
# between-PV covariance and the mean within-PV (BRR-based) covariance.
# This is NOT the standard Rubin full-T Wald statistic divided by k.
s09_d1_manual <- function(qhat, uhat, df_complete = 79) {
  s09_stopif(is.matrix(qhat) && is.numeric(qhat) &&
               length(dim(uhat)) == 3L && is.numeric(uhat),
             'D1 requires numeric k-by-M coefficients and k-by-k-by-M covariance.')
  k <- nrow(qhat); m <- ncol(qhat)
  s09_stopif(k >= 2L && m == 10L && identical(dim(uhat), c(k, k, m)) &&
               all(is.finite(qhat)) && all(is.finite(uhat)),
             'D1 input dimensions are invalid; require all ten PVs.')
  # No implicit reordering or dropping of coefficient constraints.
  q_names <- rownames(qhat)
  if (!is.null(q_names)) {
    s09_stopif(!anyDuplicated(q_names) &&
                 identical(dimnames(uhat)[[1L]], q_names) &&
                 identical(dimnames(uhat)[[2L]], q_names),
               'D1 coefficient names/order do not match the covariance matrices.')
  }
  # Check every covariance, not only their pooled average.
  for (pv in seq_len(m)) {
    Ui <- uhat[, , pv, drop = TRUE]
    s09_stopif(max(abs(Ui - t(Ui))) < 1e-9 &&
                 min(eigen(Ui, symmetric = TRUE,
                           only.values = TRUE)$values) >
                 1e-10 * max(1, max(diag(Ui))),
               paste('D1 within-PV covariance is singular or nonsymmetric:', pv))
  }
  ubar <- apply(uhat, c(1L, 2L), mean)
  B <- stats::cov(t(qhat))
  s09_stopif(max(abs(ubar - t(ubar))) < 1e-9 &&
               min(eigen(ubar, symmetric = TRUE, only.values = TRUE)$values) >
               1e-10 * max(1, max(diag(ubar))),
             'D1 within-PV covariance is not positive definite/well-conditioned.')
  qbar <- rowMeans(qhat)
  r <- (1 + 1/m) * sum(diag(B %*% solve(ubar))) / k
  s09_stopif(is.finite(r) && r >= 0,
             'D1 relative variance increase invalid.')
  F <- as.numeric(crossprod(qbar, solve((1 + r) * ubar, qbar)) / k)
  s09_stopif(is.finite(F) && F >= 0 && df_complete > 4,
             'D1 F statistic or complete-data df invalid.')
  t <- k * (m - 1)
  a <- r * t / (t - 2)
  vstar <- df_complete * (df_complete + 1) / (df_complete + 3)
  h2 <- vstar - 2 * (1 + a)
  h4 <- vstar - 4 * (1 + a)
  s09_stopif(t > 4 && h2 > 0 && h4 > 0,
             'Reiter correction outside its validated finite-df domain.')
  z <- 1/h4 + (
    a^2*h2 / ((1+a)^2*h4) +
      8*a^2*h2 / ((1+a)*h4^2) +
      4*a^2 / ((1+a)*h4) +
      4*a^2 / (h4*h2) +
      16*a^2*h2 / h4^3 +
      8*a^2 / h4^2
  ) / (t - 4)
  df2 <- 4 + 1 / z
  s09_stopif(is.finite(df2) && df2 > 0 && df2 <= df_complete,
             'Reiter denominator df invalid.')
  list(F = F, df1 = k, df2 = df2, RIV = r,
       p = stats::pf(F, df1 = k, df2 = df2, lower.tail = FALSE))
}

s09_d1_fixture <- function(k, variation = 1, df_complete = 79) {
  m <- 10L
  nm <- paste0('b', seq_len(k))
  Q <- outer(seq_len(k), seq_len(m), function(i, j) {
    0.2 * i + variation * (0.05 * sin(i + j) + 0.025 * cos(i * j))
  })
  rownames(Q) <- nm
  colnames(Q) <- paste0('PV', seq_len(m))
  U0 <- diag(seq(0.8, 1.5, length.out = k)) +
    0.08 * matrix(1, k, k)
  U <- array(rep(U0, m), dim = c(k, k, m),
             dimnames = list(nm, nm, colnames(Q)))
  manual <- s09_d1_manual(Q, U, df_complete = df_complete)
  external <- mitml::testConstraints(
    qhat = Q, uhat = U, constraints = nm,
    method = 'D1', df.com = df_complete)
  ref <- external$test
  expected <- c(F = as.numeric(ref[1L, 'F.value']),
                df1 = as.numeric(ref[1L, 'df1']),
                df2 = as.numeric(ref[1L, 'df2']),
                RIV = as.numeric(ref[1L, 'RIV']),
                p = as.numeric(ref[1L, 'P(>F)']))
  observed <- unlist(manual, use.names = TRUE)
  s09_stopif(all(vapply(names(expected), function(nm)
    s09_close(observed[[nm]], expected[[nm]], tolerance = 1e-8),
    logical(1))),
    paste('Independent D1/Reiter result differs from mitml: k =', k,
          'variation =', variation))
  data.frame(k = k, variation = variation,
             F_manual = manual$F, F_mitml = expected[['F']],
             RIV_manual = manual$RIV, RIV_mitml = expected[['RIV']],
             denominator_df_manual = manual$df2,
             denominator_df_mitml = expected[['df2']],
             p_manual = manual$p, p_mitml = expected[['p']],
             max_absolute_difference = max(abs(observed - expected)),
             status = 'PASS', stringsAsFactors = FALSE)
}


# Tested on synthetic PV coefficient arrays in this script. After independent
# authorisation by a later substantive runner, the same function can calculate
# multi-parameter D1 tests from ten fitted design-based PV results. Renaming
# constrained parameters to syntactic names avoids parsing difficulties with
# treatment-contrast labels that contain spaces/punctuation.
s09_d1_from_per_pv <- function(per_pv, coefficient_names, df_complete = 79,
                               crosscheck = TRUE) {
  s09_stopif(is.list(per_pv) && length(per_pv) == 10L &&
               is.character(coefficient_names) &&
               length(coefficient_names) >= 2L &&
               !anyNA(coefficient_names) &&
               !anyDuplicated(coefficient_names),
             'D1 runner requires ten PV fits and distinct >=2 coefficient names.')
  k <- length(coefficient_names)
  safe_names <- paste0('s09_beta_', seq_len(k))
  q <- matrix(NA_real_, nrow=k, ncol=10L,
              dimnames=list(safe_names, paste0('PV',seq_len(10L))))
  u <- array(NA_real_, dim=c(k,k,10L),
             dimnames=list(safe_names,safe_names,paste0('PV',seq_len(10L))))
  for (m in seq_len(10L)) {
    obj <- per_pv[[m]]
    s09_stopif(is.list(obj) && is.numeric(obj$beta) &&
                 is.matrix(obj$U) && is.numeric(obj$U) &&
                 !anyDuplicated(names(obj$beta)) &&
                 !anyDuplicated(rownames(obj$U)) &&
                 !anyDuplicated(colnames(obj$U)) &&
                 identical(nrow(obj$U),length(obj$beta)) &&
                 identical(ncol(obj$U),length(obj$beta)) &&
                 setequal(names(obj$beta),rownames(obj$U)) &&
                 setequal(names(obj$beta),colnames(obj$U)) &&
                 all(coefficient_names %in% names(obj$beta)) &&
                 all(coefficient_names %in% rownames(obj$U)) &&
                 all(coefficient_names %in% colnames(obj$U)),
               paste('PV estimate/covariance missing requested constraints:',m))
    q[,m] <- unname(obj$beta[coefficient_names])
    u[,,m] <- unname(obj$U[coefficient_names,coefficient_names,drop=FALSE])
  }
  manual <- s09_d1_manual(q, u, df_complete=df_complete)
  external_delta <- NA_real_
  if (isTRUE(crosscheck)) {
    s09_stopif(requireNamespace('mitml', quietly=TRUE),
               'mitml is needed for independent D1 validation.')
    external <- mitml::testConstraints(qhat=q,uhat=u,
                                       constraints=safe_names,method='D1',df.com=df_complete)$test
    expected <- c(F=as.numeric(external[1L,'F.value']),
                  df1=as.numeric(external[1L,'df1']),
                  df2=as.numeric(external[1L,'df2']),
                  RIV=as.numeric(external[1L,'RIV']),
                  p=as.numeric(external[1L,'P(>F)']))
    actual <- unlist(manual, use.names=TRUE)[names(expected)]
    s09_stopif(s09_close(actual,expected,tolerance=1e-8),
               'D1 test differs from independent mitml implementation.')
    external_delta <- max(abs(actual-expected))
  }
  c(manual, list(coefficient_names=coefficient_names,
                 independent_max_abs_difference=external_delta,
                 df_complete=df_complete,
                 status='VALIDATED_ALGORITHM_NOT_SUBSTANTIVE_AUTHORISATION'))
}

# Recover an approved v2.4 frame ONLY via the checksum-locked Script 08 v1.2
# loader and Script 07 model-frame extractor. Factor contrasts are intentionally
# retained from approved G10 coding; no automatic formula recoding/na.omit.
s09_term_matrix <- function(bundle, extract_model_frame, frame_assertion,
                            model, domain, common_group=NULL) {
  spec <- bundle$specifications$formulas[[model]]
  s09_stopif(!is.null(spec) && domain %in% spec$allowed_outcomes,
             paste('Unapproved model/domain:',model,domain))
  d <- extract_model_frame(bundle,model,outcome=domain,
                           comparison=common_group)
  frame_assertion(bundle,d,model,domain,comparison=common_group)
  f <- stats::reformulate(spec$source_variables)
  X <- stats::model.matrix(f,data=d)
  s09_stopif(nrow(X)==nrow(d) && !anyNA(X) && all(is.finite(X)) &&
               qr(X,tol=1e-7)$rank==ncol(X),
             paste('Missing/nonfinite/aliased model matrix:',model,domain))
  terms <- attr(stats::terms(f),'term.labels')
  assignment <- as.integer(attr(X,'assign'))
  s09_stopif(length(assignment)==ncol(X) &&
               all(assignment>=0 & assignment<=length(terms)),
             'Invalid matrix term-assignment metadata.')
  term_map <- data.frame(coefficient=colnames(X),
                         term=c('(Intercept)',terms)[assignment+1L],
                         stringsAsFactors=FALSE)
  list(X=X,frame=d,term_map=term_map,spec=spec)
}

# This is a byte-level fingerprint for *local reproducibility checking*, not a
# digital signature or a substitute for researcher approval. The file is created
# in R's temporary directory, not under data/private or an earlier run archive.
s09_object_md5 <- function(x) {
  tmp <- tempfile(pattern='s09_obj_',fileext='.rds')
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(x,tmp,version=3,compress=FALSE)
  s09_readonly_md5(tmp)
}

# Production-shaped fixture: an entire ten-PV sequence with named beta and
# full coefficient covariance for the requested (synthetic) hypothesis.
# The same function is used for 48 primary + nine secondary end-to-end tests.
s09_artificial_pv_fits <- function(coefficient_names, fixture_id=1L,
                                   between_scale=1) {
  s09_stopif(is.character(coefficient_names) &&
               length(coefficient_names)>=1L && !anyNA(coefficient_names) &&
               all(nzchar(coefficient_names)) && !anyDuplicated(coefficient_names),
             'Synthetic fixture requires unique named coefficients.')
  k <- length(coefficient_names)
  s09_stopif(is.numeric(fixture_id) && length(fixture_id)==1L &&
               is.finite(fixture_id) && is.numeric(between_scale) &&
               length(between_scale)==1L && is.finite(between_scale) &&
               between_scale>=0,
             'Invalid artificial fixture specifications.')
  U <- diag(seq(0.8,1.5,length.out=k),nrow=k,ncol=k) +
    matrix(0.04,k,k)
  dimnames(U) <- list(coefficient_names,coefficient_names)
  lapply(seq_len(10L),function(m) {
    j <- seq_len(k)
    b <- 0.15*j + 0.012*(fixture_id %% 11L) +
      between_scale*(0.04*sin(j+m+fixture_id/9) +
                       0.017*cos(j*m+fixture_id/13))
    names(b) <- coefficient_names
    list(beta=b,U=U)
  })
}

# Validate one single-coefficient hypothesis using the SAME pooling and
# Barnard-Rubin functions downstream scripts would call, not scalar shortcuts.
s09_single_from_per_pv <- function(per_pv,coefficient_name,
                                   pool_function,inference_function,
                                   df_complete=79) {
  s09_stopif(is.list(per_pv) && length(per_pv)==10L &&
               length(coefficient_name)==1L &&
               is.character(coefficient_name) && nzchar(coefficient_name),
             'Single-term runner expects one coefficient and ten PVs.')
  z <- lapply(per_pv,function(x) {
    s09_stopif(is.numeric(x$beta) &&
                 coefficient_name %in% names(x$beta) &&
                 is.matrix(x$U) &&
                 coefficient_name %in% rownames(x$U) &&
                 coefficient_name %in% colnames(x$U),
               'A single-term coefficient or covariance entry is absent.')
    list(beta=x$beta[coefficient_name],
         U=x$U[coefficient_name,coefficient_name,drop=FALSE])
  })
  pooled <- pool_function(z)
  out <- inference_function(pooled,df_complete=df_complete)
  s09_stopif(nrow(out)==1L && identical(as.character(out$term),
                                        coefficient_name) &&
               is.finite(out$p_unadjusted) &&
               out$p_unadjusted>=0 && out$p_unadjusted<=1,
             'Invalid single-coefficient pooled inference.')
  as.numeric(out$p_unadjusted)
}

# Script 08 verified its 12 sources *at the time of its run*. Detect any
# subsequent mutation of those historical files too; a checksum of the archived
# manifest alone does not imply that the referenced source files still match.
s09_verify_script08_archived_sources <- function(path) {
  s09_stopif(file.exists(path),'Archived Script 08 source manifest missing.')
  x <- utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
  required <- c('role','original_path','resolved_path_after','md5_after',
                'unchanged')
  s09_stopif(all(required %in% names(x)) && nrow(x)==12L &&
               !anyDuplicated(x$role) && all(x$unchanged),
             'Prior Script 08 did not successfully lock all 12 sources.')
  paths <- as.character(x$original_path)
  s09_stopif(all(file.exists(paths)),
             'An originally protected Script 08 source no longer exists.')
  current_paths <- vapply(paths,normalizePath,character(1),
                          winslash='/',mustWork=TRUE)
  current_hashes <- vapply(paths,s09_readonly_md5,character(1))
  s09_stopif(identical(unname(current_paths),
                       as.character(x$resolved_path_after)) &&
               identical(unname(current_hashes),as.character(x$md5_after)),
             'A source protected by Script 08 changed after its accepted run.')
  invisible(TRUE)
}

# Strict downstream loader: rechecks EVERY source protected by the successful
# v1.2 run, inventories and entire Script08 v2.4 bundle/masks. A handoff cannot
# be reused merely because four high-profile hashes still match.
# The loader returns rules and evidence, NEVER authorises model estimation.
s09_load_rules_handoff <- function(script09_handoff_path,
                                   reconstruct_v24_masks=TRUE) {
  s09_stopif(is.character(script09_handoff_path) &&
               length(script09_handoff_path)==1L &&
               file.exists(script09_handoff_path),
             'Script 09 rules handoff is absent.')
  h <- readRDS(script09_handoff_path)
  s09_stopif(is.list(h) && identical(h$version,'script09_v1_2') &&
               identical(h$status,'PASS_INFERENTIAL_TESTING_RULES_VALIDATION_ONLY') &&
               identical(h$substantive_models_authorised,FALSE) &&
               identical(h$publication_df_policy_finalised,FALSE),
             'Handoff is unvalidated or incorrectly authorises a final policy/model.')
  expected_roles <- c('Script09_source','Script08_source','Script07_source',
                      'current_v24','current_mapping','researcher_decisions','working_blocks',
                      'v24_catalogue','Script08_handoff','Script08_checks','Script08_numeric',
                      'Script08_manifest','Script08_gates')
  x <- h$protected_source_manifest
  s09_stopif(is.data.frame(x) &&
               all(c('role','path','resolved_path','md5') %in% names(x)) &&
               nrow(x)==length(expected_roles) &&
               identical(as.character(x$role),expected_roles) &&
               !anyNA(x[,c('role','path','resolved_path','md5')]) &&
               all(nzchar(as.character(x$md5))) &&
               all(file.exists(as.character(x$path))),
             'Rules handoff lacks its full 13-file source lock.')
  actual_paths <- vapply(as.character(x$path),normalizePath,character(1),
                         winslash='/',mustWork=TRUE)
  actual_md5 <- vapply(as.character(x$path),s09_readonly_md5,character(1))
  s09_stopif(identical(unname(actual_paths),as.character(x$resolved_path)) &&
               identical(unname(actual_md5),as.character(x$md5)),
             'A validated Script 09 source, path, model register or archive changed.')
  getpath <- function(role) as.character(x$path[match(role,x$role)])
  s09_verify_script08_archived_sources(getpath('Script08_manifest'))
  s09_stopif(identical(getpath('Script09_source'),h$script09_source_path) &&
               identical(getpath('Script08_handoff'),
                         h$script08_validation_handoff_path) &&
               identical(getpath('current_v24'),h$canonical_data_rds) &&
               identical(getpath('current_mapping'),h$canonical_mapping) &&
               identical(h$script09_source_md5,
                         as.character(x$md5[x$role=='Script09_source'])) &&
               identical(h$canonical_data_md5,
                         as.character(x$md5[x$role=='current_v24'])) &&
               identical(h$canonical_mapping_md5,
                         as.character(x$md5[x$role=='current_mapping'])),
             'Handoff path or checksum fields disagree with the 13-file manifest.')
  h08 <- readRDS(getpath('Script08_handoff'))
  s09_stopif(identical(h08$script08_version,'v1.2') &&
               identical(h08$status,'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
               identical(h08$substantive_models_authorised,FALSE) &&
               identical(h08$canonical_data_md5,h$canonical_data_md5) &&
               identical(h08$canonical_mapping_md5,h$canonical_mapping_md5),
             'Parent Script 08 handoff no longer agrees with current rules.')
  p <- h$primary_family; z <- h$secondary_family
  s09_stopif(is.data.frame(p) && nrow(p)==48L &&
               is.data.frame(z) && nrow(z)==9L &&
               all(c('model','outcome','predictor','test_type','numerator_df',
                     'coefficient_names','family') %in% names(p)) &&
               all(c('reduced_model','full_model','outcome','numerator_df',
                     'full_U1_tested_coefficient_names','family') %in% names(z)) &&
               !anyDuplicated(p[c('model','outcome','predictor')]) &&
               !anyDuplicated(z[c('reduced_model','full_model','outcome')]) &&
               all(p$family=='primary_48') && all(z$family=='secondary_9') &&
               sum(p$test_type=='D1_joint')==6L &&
               sum(p$test_type=='single_coefficient_BR')==42L &&
               identical(s09_object_md5(p),h$primary_inventory_md5) &&
               identical(s09_object_md5(z),h$secondary_inventory_md5),
             'Current hypothesis inventory changed or cannot be authenticated.')
  s09_stopif(is.data.frame(h$hypothesis_family_policy) &&
               nrow(h$hypothesis_family_policy)==2L &&
               all(h$hypothesis_family_policy$decision_status==
                     'FIXED_FOR_VALIDATION_PENDING_RESEARCHER_FINAL_APPROVAL') &&
               identical(h$coefficient_reference,
                         'Barnard_Rubin_df_complete_79_PROVISIONAL') &&
               identical(h$joint_reference,
                         'D1_Reiter_df_complete_79_PROVISIONAL'),
             'Unapproved hypothesis-family or df-policy change detected.')
  if (isTRUE(reconstruct_v24_masks)) {
    env08 <- new.env(parent=globalenv())
    assign('RUN_SCRIPT08_AUTOMATICALLY',FALSE,envir=env08)
    sys.source(getpath('Script08_source'),envir=env08)
    rebuilt <- env08$stage2_p2_load_v24_validated_bundle(
      getpath('Script08_handoff'))
    s09_stopif(identical(rebuilt$bundle$specifications$version,
                         'script08_v1_2_v24_masks') &&
                 length(rebuilt$bundle$specifications$model_masks)==53L &&
                 length(rebuilt$bundle$specifications$common_sample_masks)==46L &&
                 identical(rebuilt$bundle$regressions_authorised,FALSE),
               'Current v2.4 model eligibility could not be independently rebuilt.')
  }
  h
}

run_stage2_script09 <- function(
    script08_run = paste0(
      'output/private/inferential_modeling/2022/',
      'design_based_regression_engine_validation/',
      'run_20261118_211531_pid23000'),
    script09_path = 'scripts/2022/06_inferential_modeling/09_inferential_testing_reporting_validation.R',
    output_root = 'output/private/inferential_modeling/2022/inferential_testing_reporting_validation',
    df_complete_reference = 79L,
    alpha = 0.05) {
  # The design-degf=79 reference is the previously established, explicitly
  # evaluated reference rule. Model-residual df and infinite-df results remain
  # sensitivity calculations and are NOT silently promoted as final policy.
  s09_stopif(is.numeric(df_complete_reference) &&
               length(df_complete_reference)==1L &&
               is.finite(df_complete_reference) &&
               df_complete_reference==79L &&
               is.numeric(alpha) && length(alpha)==1L &&
               is.finite(alpha) && identical(alpha,0.05),
             'Changed df/FDR policy requires a new documented researcher decision.')
  started <- Sys.time()
  out <- file.path(output_root,paste0('run_',format(started,'%Y%m%d_%H%M%S'),
                                      '_pid',Sys.getpid()))
  s09_stopif(!dir.exists(out),'Refusing to overwrite a Script 09 run directory.')
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  s09_stopif(dir.exists(out),'Cannot create Script 09 output directory.')
  checks <- list(); sources <- NULL; md5_before <- NULL
  resolved_before <- NULL; manifest <- NULL
  model_audit <- NULL; primary <- NULL; secondary <- NULL
  d1_cases <- NULL; fdr_cases <- NULL; residual_audit <- NULL
  handoff <- NULL; error_message <- ''
  df_policy <- NULL; family_policy <- NULL
  production_d1 <- NULL; integrated <- NULL
  record <- function(id,ok,note='') {
    checks[[length(checks)+1L]] <<- data.frame(
      check=id,status=if(isTRUE(ok)) 'PASS' else 'FAIL',
      note=as.character(note),stringsAsFactors=FALSE)
    if(!isTRUE(ok)) stop(paste('SCRIPT09 CONTROLLED STOP:',id,note),call.=FALSE)
    invisible(TRUE)
  }
  csv_out <- function(x,filename) {
    path <- file.path(out,filename)
    s09_stopif(!file.exists(path),paste('Refusing to overwrite:',path))
    utils::write.csv(x,path,row.names=FALSE,na='',fileEncoding='UTF-8')
    invisible(path)
  }
  rds_out <- function(x,filename) {
    path <- file.path(out,filename)
    s09_stopif(!file.exists(path),paste('Refusing to overwrite:',path))
    saveRDS(x,path,version=3)
    invisible(path)
  }
  success <- tryCatch({
    record('required_packages_present',
           all(vapply(c('survey','mitml'),requireNamespace,
                      logical(1),quietly=TRUE)),
           'survey and mitml must be installed; no automatic installation.')
    accepted08 <- file.path(script08_run,
                            '06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds')
    checks08_path <- file.path(script08_run,
                               '01_SCRIPT08_IMPLEMENTATION_CHECKS.csv')
    numerical08_path <- file.path(script08_run,
                                  '02_THREE_DOMAIN_FULL_COVARIANCE_NUMERIC_SUMMARY.csv')
    manifest08_path <- file.path(script08_run,
                                 '03_READ_ONLY_SOURCE_MANIFEST.csv')
    gates08_path <- file.path(script08_run,
                              '04_NEXT_STAGE_INFERENTIAL_GATES.csv')
    record('accepted_script08_handoff_exists',file.exists(accepted08),accepted08)
    h08 <- readRDS(accepted08)
    record('accepted_script08_version_and_scope',
           is.list(h08) && identical(h08$script08_version,'v1.2') &&
             identical(h08$status,'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
             identical(h08$substantive_models_authorised,FALSE) &&
             identical(h08$demonstration_only,TRUE),
           'A passing 83-check Script 08 v1.2 handoff is mandatory.')
    source_paths <- c(
      Script09_source=script09_path,
      Script08_source=h08$script08_path,
      Script07_source=h08$script07_path,
      current_v24=h08$canonical_data_rds,
      current_mapping=h08$canonical_mapping,
      researcher_decisions=h08$canonical_specification_register,
      working_blocks=h08$canonical_working_register,
      v24_catalogue=h08$current_mask_catalogue_path,
      Script08_handoff=accepted08,
      Script08_checks=checks08_path,
      Script08_numeric=numerical08_path,
      Script08_manifest=manifest08_path,
      Script08_gates=gates08_path)
    record('all_required_inputs_exist',all(file.exists(source_paths)),
           paste(names(source_paths)[!file.exists(source_paths)],collapse='; '))
    sources <- source_paths
    resolved_before <- vapply(sources,normalizePath,character(1),
                              winslash='/',mustWork=TRUE)
    md5_before <- vapply(sources,s09_readonly_md5,character(1))
    record('current_v24_hash_matches_accepted_handoff',
           identical(unname(md5_before[['current_v24']]),
                     h08$canonical_data_md5),
           'Never silently fall back to v2.1 or Cleaned_24.')
    record('current_mapping_register_and_script_hashes_locked',
           identical(unname(md5_before[['current_mapping']]),
                     h08$canonical_mapping_md5) &&
             identical(unname(md5_before[['researcher_decisions']]),
                       h08$canonical_register_md5) &&
             identical(unname(md5_before[['working_blocks']]),
                       h08$canonical_working_register_md5) &&
             identical(unname(md5_before[['Script07_source']]),
                       h08$script07_source_md5) &&
             identical(unname(md5_before[['Script08_source']]),
                       h08$script08_source_md5) &&
             identical(unname(md5_before[['v24_catalogue']]),
                       h08$current_mask_catalogue_md5),
           'Model and correction provenance must match the validated v2.4 handoff.')
    checks08 <- utils::read.csv(checks08_path,stringsAsFactors=FALSE,
                                check.names=FALSE)
    record('Script08_all_83_individual_checks_pass',
           all(c('check','status') %in% names(checks08)) &&
             nrow(checks08)==83L && !anyDuplicated(checks08$check) &&
             all(checks08$status=='PASS'),
           'Do not accept an RStudio summary without the complete 83-check audit.')
    m08 <- utils::read.csv(manifest08_path,stringsAsFactors=FALSE,
                           check.names=FALSE)
    record('Script08_all_12_sources_unchanged',
           nrow(m08)==12L &&
             all(c('role','md5_before','md5_after','unchanged') %in% names(m08)) &&
             !anyDuplicated(m08$role) &&
             all(m08$unchanged) &&
             identical(as.character(m08$md5_before),as.character(m08$md5_after)) &&
             setequal(m08$role,c('original_v21','current_v24','current_mapping',
                                 'specification_decisions','candidate_decisions',
                                 'updated_working_blocks','original_Script07_handoff',
                                 'original_Script07_source_manifest','Script07_source',
                                 'Script08_source','G04_checks','G04_numeric')),
           'Verify all 12 source hashes, not just a run status string.')
    for (role in c('current_v24','current_mapping','Script07_source','Script08_source')) {
      record(paste0('Script08_manifest_current_',role),
             identical(unname(md5_before[[role]]),
                       as.character(m08$md5_after[match(role,m08$role)])),
             'Archived Script 08 source record must equal current protected file.')
    }
    record('Script08_all_original_12_sources_still_match_archived_hashes',
           isTRUE(s09_verify_script08_archived_sources(manifest08_path)),
           'Historical Script 08 protections remain valid on the Script 09 date.')
    n08 <- utils::read.csv(numerical08_path,stringsAsFactors=FALSE,
                           check.names=FALSE)
    numeric_keys <- c('domain','n_students','n_schools','plausible_values',
                      'fay_replicates','fay_coefficient','model_matrix_columns',
                      'nominal_weekend_factor_df','max_beta_abs_diff',
                      'max_full_covariance_abs_diff',
                      'max_pooled_covariance_abs_diff',
                      'max_mitools_covariance_abs_diff',
                      'no_estimates_exported')
    record('Script08_three_domain_full_covariance_results',
           all(numeric_keys %in% names(n08)) && nrow(n08)==3L &&
             setequal(n08$domain,c('MATH','READ','SCIE')) &&
             all(n08$n_students==7600L) &&
             all(n08$n_schools==275L) &&
             all(n08$plausible_values==10L) &&
             all(n08$fay_replicates==80L) &&
             all(n08$fay_coefficient==0.5) &&
             all(n08$model_matrix_columns==12L) &&
             all(n08$nominal_weekend_factor_df==8L) &&
             all(n08$no_estimates_exported) &&
             all(vapply(n08[numeric_keys[9:12]],function(x)
               is.numeric(x) && all(is.finite(x) & abs(x)<2e-6),logical(1))),
           'Accepted independent 10-PV/80-BRR full-coefficient covariance tests.')
    g08 <- utils::read.csv(gates08_path,stringsAsFactors=FALSE,
                           check.names=FALSE)
    record('Script08_inferential_restrictions_not_prematurely_approved',
           all(c('gate','status') %in% names(g08)) &&
             any(g08$gate=='Substantive_survey_weighted_achievement_regressions') &&
             identical(as.character(g08$status[
               match('Substantive_survey_weighted_achievement_regressions',
                     g08$gate)]),'NOT_AUTHORISED_BY_SCRIPT08'),
           'Inferential rule validation must not be mistaken for substantive estimation.')
    s08 <- new.env(parent=globalenv())
    assign('RUN_SCRIPT08_AUTOMATICALLY',FALSE,envir=s08)
    sys.source(h08$script08_path,envir=s08)
    record('current_Script08_v12_loader_available',
           is.function(s08$stage2_p2_load_v24_validated_bundle) &&
             is.function(s08$stage2_p2_assert_approved_frame) &&
             is.function(s08$stage2_p2_pool_pvs) &&
             is.function(s08$stage2_p2_coefficient_inference),
           'Only the current validated Script 08 source may construct v2.4 frames.')
    loaded <- s08$stage2_p2_load_v24_validated_bundle(accepted08)
    bundle <- loaded$bundle
    extractor <- loaded$extract_model_frame
    spec <- bundle$specifications
    record('Script08_handoff_reloaded_v24_source_and_masks',
           identical(spec$version,'script08_v1_2_v24_masks') &&
             identical(spec$source_rds_md5,h08$canonical_data_md5) &&
             identical(bundle$regressions_authorised,FALSE) &&
             length(spec$formulas)==19L &&
             length(spec$model_masks)==53L &&
             length(spec$common_sample_masks)==46L &&
             is.function(extractor),
           'Saved v2.4 model masks independently rebuilt by Script 08 loader.')
    # Audit complete model/outcome inventory; no scores are fitted.
    audit_rows <- list(); krow <- 0L
    for(model in names(spec$formulas)) {
      domains <- spec$formulas[[model]]$allowed_outcomes
      masks <- lapply(domains,function(dom)
        spec$model_masks[[paste(model,dom,sep='__')]])
      record(paste0('cross_outcome_mask_invariance_',model),
             length(masks)>=1L &&
               all(vapply(masks,function(x) identical(unname(x),unname(masks[[1L]])),logical(1))),
             'Outcome PV columns complete: equal model-specific eligibility across domains.')
      for (dom in domains) {
        entry <- s09_term_matrix(bundle,extractor,
                                 s08$stage2_p2_assert_approved_frame,model,dom)
        X <- entry$X
        design_df <- NA_real_
        if(dom=='MATH') {
          svy <- survey::svrepdesign(
            data=entry$frame,weights=~W_FSTUWT,
            repweights=entry$frame[,paste0('W_FSTURWT',1:80),drop=FALSE],
            type='Fay',rho=0.5,combined.weights=TRUE,mse=TRUE)
          design_df <- as.numeric(survey::degf(svy))
          s09_stopif(is.finite(design_df) && design_df==79L &&
                       isTRUE(all.equal(as.numeric(svy$scale),0.05)),
                     paste('Fay-BRR df/scale not as expected:',model))
          rm(svy)
        }
        krow <- krow+1L
        audit_rows[[krow]] <- data.frame(model=model,outcome=dom,
                                         n_students=nrow(X),n_schools=length(unique(entry$frame$school_id)),
                                         n_source_predictors=length(entry$spec$source_variables),
                                         n_coefficients=ncol(X),matrix_rank=qr(X,tol=1e-7)$rank,
                                         design_complete_df_MATH=design_df,
                                         model_residual_df_MATH=if(is.finite(design_df))
                                           design_df-(ncol(X)-1L) else NA_real_,
                                         full_rank=TRUE,source='validated_v24_masks_no_estimation',
                                         stringsAsFactors=FALSE)
        rm(entry,X)
      }
    }
    model_audit <- do.call(rbind,audit_rows)
    record('all_19_models_53_domain_matrices_validated',
           nrow(model_audit)==53L &&
             length(unique(model_audit$model))==19L &&
             all(model_audit$full_rank) &&
             all(model_audit$design_complete_df_MATH[
               is.finite(model_audit$design_complete_df_MATH)]==79L),
           'No model fitting, but complete current masked-matrix feasibility checks.')
    # This is a DECISION REGISTER, not approval of one universal publication
    # complete-data-df convention. Both survey design df and the model-adjusted
    # residual alternative are retained for every model/outcome. Inference with
    # cluster-level terms and sparse factors requires model-specific review.
    df_policy <- data.frame(
      model=model_audit$model,outcome=model_audit$outcome,
      n_students=model_audit$n_students,
      n_schools=model_audit$n_schools,
      n_coefficients=model_audit$n_coefficients,
      design_complete_df_reference=rep(as.numeric(df_complete_reference),
                                       nrow(model_audit)),
      model_residual_df_alternative=as.numeric(df_complete_reference)-
        (model_audit$n_coefficients-1L),
      large_sample_Rubin_alternative=rep('Inf_sensitivity',nrow(model_audit)),
      proposed_primary='design_degf_79_IMPLEMENTATION_REFERENCE',
      decision_status='RESEARCHER_FINAL_APPROVAL_PENDING',
      applies_to='Barnard_Rubin_single_and_D1_Reiter_joint',
      interpretation_note=paste('79 derives from the 80 Fay replicate design;',
                                'adjusted df, sparse factors and school-level',
                                'inference require model-specific review.'),
      stringsAsFactors=FALSE)
    record('all_53_complete_data_df_alternatives_audited',
           nrow(df_policy)==53L &&
             all(df_policy$design_complete_df_reference==79L) &&
             all(is.finite(df_policy$model_residual_df_alternative) &
                   df_policy$model_residual_df_alternative>4) &&
             all(df_policy$decision_status=='RESEARCHER_FINAL_APPROVAL_PENDING'),
           'Reference 79 vs residual alternatives exposed, not finalised.')
    # Primary 48 are comparisons of nonbackground I1/O1/C1 constructs. Some
    # predictors are multi-category and require a D1 joint test as a single
    # *construct-level* hypothesis, never eight independent discoveries.
    baseline <- spec$formulas[['B1_background_school_scale']]$source_variables
    prim_models <- c('I1_in_school_core','O1_out_of_school_core',
                     'C1_combined_ict_core')
    prim_roles <- c('primary_in_school','primary_out_of_school',
                    'primary_combined_ict')
    primary_rows <- list(); p <- 0L
    for(i in seq_along(prim_models)) {
      model <- prim_models[i]; x <- spec$formulas[[model]]
      record(paste0('primary_role_and_baseline_',model),
             identical(x$role,prim_roles[i]) &&
               all(c('MATH','READ','SCIE') %in% x$allowed_outcomes) &&
               all(baseline %in% x$source_variables),
             'Use approved theoretical roles, not RF rank to assemble hypotheses.')
      for(dom in c('MATH','READ','SCIE')) {
        e <- s09_term_matrix(bundle,extractor,
                             s08$stage2_p2_assert_approved_frame,model,dom)
        for(v in setdiff(x$source_variables,baseline)) {
          cols <- e$term_map$coefficient[e$term_map$term==v]
          k <- length(cols)
          is_weekend <- v %in% c('st_digital_learning_weekend_hours',
                                 'st_digital_leisure_weekend_hours')
          s09_stopif(k==(if(is_weekend) 8L else 1L),
                     paste('Unexpected expanded contrast count:',model,dom,v))
          p <- p+1L
          primary_rows[[p]] <- data.frame(
            model=model,outcome=dom,predictor=v,
            test_type=if(k==1L) 'single_coefficient_BR' else 'D1_joint',
            numerator_df=k,coefficient_names=paste(cols,collapse=' | '),
            family='primary_48',family_alpha=alpha,
            adjustment_primary='BH',adjustment_sensitivity='BY',
            status='PRESPECIFIED_NOT_FITTED',stringsAsFactors=FALSE)
        }
      }
    }
    primary <- do.call(rbind,primary_rows)
    primary <- primary[order(match(primary$model,prim_models),
                             match(primary$outcome,c('MATH','READ','SCIE')),
                             primary$predictor),,drop=FALSE]
    rownames(primary) <- NULL
    record('primary_48_hypothesis_family_exact',
           nrow(primary)==48L &&
             length(unique(primary$predictor))==10L &&
             sum(primary$test_type=='single_coefficient_BR')==42L &&
             sum(primary$test_type=='D1_joint')==6L &&
             !anyDuplicated(primary[c('model','outcome','predictor')]),
           'One joint hypothesis per 9-category weekend factor, not eight tests.')
    # Secondary nested block questions: all comparisons use one common mask.
    cmp_group <- 'full_I1_O1_union_nested_block'
    reduced_names <- c('B1_background_school_scale',
                       'I1_in_school_core','O1_out_of_school_core')
    expected_delta_k <- c(22L,18L,4L)
    secondary_rows <- list(); ix <- 0L
    for(dom in c('MATH','READ','SCIE')) {
      cm <- spec$common_sample_masks[[paste(cmp_group,dom,sep='__')]]
      s09_stopif(is.logical(cm) && !anyNA(cm) && sum(cm)==7354L,
                 paste('Validated U1 common sample is not n=7354:',dom))
      full <- s09_term_matrix(bundle,extractor,
                              s08$stage2_p2_assert_approved_frame,
                              'U1_complete_in_out_union',dom,common_group=cmp_group)
      for(i in seq_along(reduced_names)) {
        reduced <- s09_term_matrix(bundle,extractor,
                                   s08$stage2_p2_assert_approved_frame,
                                   reduced_names[i],dom,common_group=cmp_group)
        shared <- colnames(reduced$X)
        s09_stopif(all(shared %in% colnames(full$X)),
                   paste('Reduced model columns not a full-model subset:',dom))
        delta <- max(abs(unname(reduced$X) -
                           unname(full$X[,shared,drop=FALSE])))
        q <- ncol(full$X)-ncol(reduced$X)
        added_coefs <- setdiff(colnames(full$X),shared)
        s09_stopif(length(added_coefs)==q &&
                     delta < 1e-10 && q==expected_delta_k[i] &&
                     nrow(reduced$X)==7354L,
                   paste('Non-nested/mismatched model matrices:',
                         reduced_names[i],dom))
        ix <- ix+1L
        secondary_rows[[ix]] <- data.frame(
          reduced_model=reduced_names[i],
          full_model='U1_complete_in_out_union',outcome=dom,
          numerator_df=q,common_n=sum(cm),
          full_U1_tested_coefficient_names=paste(added_coefs,collapse=' | '),
          contrast_source='full_U1_coefficients_on_shared_sample',
          max_shared_column_difference=delta,
          test_type='D1_joint',family='secondary_9',family_alpha=alpha,
          adjustment_primary='BH',adjustment_sensitivity='BY',
          status='PRESPECIFIED_NOT_FITTED',stringsAsFactors=FALSE)
      }
    }
    secondary <- do.call(rbind,secondary_rows)
    record('secondary_9_nested_hypothesis_family_exact',
           nrow(secondary)==9L &&
             !anyDuplicated(secondary[c('reduced_model','full_model','outcome')]) &&
             all(secondary$common_n==7354L) &&
             setequal(unique(secondary$numerator_df),c(4L,18L,22L)),
           'D1 constraints from U1 coefficient differences on a fixed sample.')
    # Keep these two families separate across all three outcomes; repeated
    # predictors appearing in different frameworks are distinct *model*
    # contrasts, not deduplicated after looking at p-values. Multilevel and
    # moderation families are outside this fixed inventory.
    family_policy <- data.frame(
      family=c('primary_48','secondary_9'),
      question=c('I1/O1/C1 non-background construct-level adjusted associations',
                 'U1 added predictor blocks on the identical n=7354 sample'),
      included_models=c('I1; O1; C1','B1 vs U1; I1 vs U1; O1 vs U1'),
      outcomes=c('MATH; READ; SCIE','MATH; READ; SCIE'),
      required_hypotheses=c(48L,9L),
      unit_of_test=c('One coefficient or one complete D1 factor term',
                     'One nested block of full-U1 coefficients'),
      within_family_primary='BH_all_hypotheses_alpha_0.05',
      within_family_sensitivity='BY_all_hypotheses_alpha_0.05',
      no_deduplication_across_outcomes=TRUE,
      if_nonestimable=paste('STOP and document non-estimable hypothesis;',
                            'do not silently shrink/redefine family'),
      dependence_note=paste('BH under suitable dependence assumptions;',
                            'BY sensitivity for general dependence'),
      decision_status='FIXED_FOR_VALIDATION_PENDING_RESEARCHER_FINAL_APPROVAL',
      stringsAsFactors=FALSE)
    record('two_disjoint_reporting_families_documented',
           nrow(family_policy)==2L &&
             identical(family_policy$required_hypotheses,c(48L,9L)) &&
             identical(as.character(family_policy$family),
                       c('primary_48','secondary_9')),
           '48 primary constructs and nine U1 block comparisons; full family required.')
    # Coefficient inference on an artificial 10-PV beta/U array. Never fit PISA
    # outcomes here. Algebraic independent Barnard-Rubin cross-check.
    nm <- c('alpha','beta')
    Q <- cbind(alpha=c(10,11,9,10.5,9.5,10.2,9.8,10.7,9.3,10.1),
               beta=c(2,2.2,1.8,2.1,1.9,2.3,2,2.15,1.85,2.05))
    U0 <- matrix(c(4,0.2,0.2,2),2L,dimnames=list(nm,nm))
    pv <- lapply(seq_len(10L),function(i) list(beta=Q[i,],U=U0))
    pooled <- s08$stage2_p2_pool_pvs(pv)
    coeff <- s08$stage2_p2_coefficient_inference(
      pooled,df_complete=df_complete_reference)
    w <- diag(pooled$Ubar); b <- diag(pooled$B); total <- diag(pooled$T)
    r <- 1.1*b/w; gamma <- 1.1*b/total
    dfold <- ifelse(r==0,Inf,9*(1+1/r)^2)
    dfobs <- (df_complete_reference+1)/(df_complete_reference+3)*
      df_complete_reference*(1-gamma)
    expected_df <- 1/(1/dfold+1/dfobs)
    tval <- pooled$beta/sqrt(total)
    expected_p <- 2*stats::pt(-abs(tval),df=expected_df)
    crit <- stats::qt(.975,df=expected_df)
    record('Barnard_Rubin_independent_finite_df_equations',
           s09_close(coeff$df,expected_df,1e-10) &&
             s09_close(coeff$p_unadjusted,expected_p,1e-10) &&
             s09_close(coeff$ci_lower,pooled$beta-crit*sqrt(total),1e-10) &&
             s09_close(coeff$ci_upper,pooled$beta+crit*sqrt(total),1e-10),
           'Independent 79-df reference t, CI, p using artificial coefficients.')
    zero <- lapply(seq_len(10L),function(i)
      list(beta=c(alpha=10,beta=2),U=U0))
    tiny <- lapply(seq_len(10L),function(i) {
      d <- (i-5.5)*1e-6
      list(beta=c(alpha=10+d,beta=2-0.5*d),U=U0)
    })
    z <- s08$stage2_p2_coefficient_inference(
      s08$stage2_p2_pool_pvs(zero),df_complete=79L)
    z2 <- s08$stage2_p2_coefficient_inference(
      s08$stage2_p2_pool_pvs(tiny),df_complete=79L)
    record('Barnard_Rubin_zero_and_nearzero_between_PV_boundary',
           s09_close(z$df,rep(79*80/82,2),1e-10) &&
             all(is.finite(z2$df)) && all(abs(z2$df-79*80/82)<1e-8),
           'No NaN/Inf at zero between-PV variance.')
    infinite <- s08$stage2_p2_coefficient_inference(pooled,df_complete=Inf)
    record('Rubin_large_sample_sensitivity_available',
           all(is.finite(infinite$p_unadjusted)) &&
             all(infinite$p_unadjusted>=0 & infinite$p_unadjusted<=1),
           'Sensitivity only; cannot supersede researcher-approved finite-df rule.')
    # Independent D1/Reiter validation for k=2,4,8,18,22, low/high PV spread.
    d1_list <- list(); ix <- 0L
    for(k in c(2L,4L,8L,18L,22L)) {
      for(spread in c(1,10)) {
        ix <- ix+1L
        d1_list[[ix]] <- s09_d1_fixture(k,variation=spread,df_complete=79)
        record(paste0('D1_Reiter_independent_k',k,'_spread',spread),TRUE,
               'Manual D1 F/RIV/denominator-df/p vs mitml::testConstraints.')
      }
    }
    d1_cases <- do.call(rbind,d1_list)
    # Negative D1 controls, plus run actual utility with synthetic parameters.
    Qbad <- outer(1:2,1:10,function(i,j) .2*i+.04*sin(i+j))
    rownames(Qbad) <- c('a','b')
    Ugood <- array(rep(diag(c(1,2)),10),dim=c(2,2,10),
                   dimnames=list(c('a','b'),c('a','b'),NULL))
    Usingular <- Ugood; Usingular[2,2,1] <- 0
    Umisnamed <- Ugood; dimnames(Umisnamed)[[2]] <- c('b','a')
    rejects <- c(
      missing_pv=s09_expect_rejection(s09_d1_manual(Qbad[,1:9,drop=FALSE],
                                                    Ugood[,,1:9,drop=FALSE])),
      singular_covariance=s09_expect_rejection(s09_d1_manual(Qbad,Usingular)),
      mismatch_names=s09_expect_rejection(s09_d1_manual(Qbad,Umisnamed)))
    record('D1_three_fail_closed_input_negative_controls',all(rejects),
           'Incorrect PV count, singular covariance, misordered coefficients.')
    synthetic_pv <- lapply(seq_len(10L),function(i)
      list(beta=setNames(Qbad[,i],c('a','b')),
           U=matrix(Ugood[,,i],2,2,dimnames=list(c('a','b'),c('a','b')))))
    refit <- s09_d1_from_per_pv(synthetic_pv,c('a','b'),
                                df_complete=79,crosscheck=TRUE)
    record('production_shaped_D1_utility_synthetic_revalidation',
           identical(refit$status,'VALIDATED_ALGORITHM_NOT_SUBSTANTIVE_AUTHORISATION') &&
             is.finite(refit$p) &&
             refit$independent_max_abs_difference < 1e-8,
           'Later runner accepts fitted vectors without estimating any models here.')
    # Exercise the ACTUAL reusable D1 runner with the shapes used by the 6
    # primary factor tests and 9 secondary U1 block tests. Reordered names
    # must be matched by identity, not their positions. Two synthetic between-
    # PV variations prevent a single benign fixture from certifying the runner.
    production_rows <- list(); ix <- 0L
    for(k in c(2L,4L,8L,18L,22L)) {
      for(spread in c(1,0.01)) {
        ix <- ix+1L
        nm <- paste0('synthetic term ',seq_len(k),' (contrast)')
        per <- s09_artificial_pv_fits(nm,fixture_id=k,
                                      between_scale=spread)
        ref <- s09_d1_from_per_pv(per,nm,df_complete=79,
                                  crosscheck=TRUE)
        # Permute each individual PV's coefficients/covariance consistently;
        # request constraints in their original order. Results must agree.
        reordered <- lapply(per,function(x) {
          ord <- rev(seq_along(x$beta))
          list(beta=x$beta[ord],U=x$U[ord,ord,drop=FALSE])
        })
        alt <- s09_d1_from_per_pv(reordered,nm,df_complete=79,
                                  crosscheck=TRUE)
        record(paste0('production_D1_named_order_k',k,'_spread',spread),
               s09_close(unlist(ref[c('F','df1','df2','RIV','p')]),
                         unlist(alt[c('F','df1','df2','RIV','p')]),1e-8) &&
                 is.finite(ref$independent_max_abs_difference) &&
                 ref$independent_max_abs_difference<1e-8,
               'Production runner invariant to per-PV name/column permutations.')
        production_rows[[ix]] <- data.frame(
          numerator_df=k,artificial_between_scale=spread,
          named_order_invariant=TRUE,
          max_independent_abs_diff=ref$independent_max_abs_difference,
          F_artificial=ref$F,denominator_df_artificial=ref$df2,
          p_artificial=ref$p,status='PASS',stringsAsFactors=FALSE)
      }
    }
    production_d1 <- do.call(rbind,production_rows)
    record('production_D1_10_cases_and_dimensions',
           nrow(production_d1)==10L &&
             setequal(production_d1$numerator_df,c(2L,4L,8L,18L,22L)) &&
             all(production_d1$named_order_invariant),
           'D1 named/subset extraction checked at k=2,4,8,18,22.')
    probe <- s09_artificial_pv_fits(c('one','two'),fixture_id=3)
    bad_incomplete <- probe[1:9]
    bad_missing <- probe
    bad_missing[[2]]$beta <- bad_missing[[2]]$beta['one']
    bad_duplicate <- c('one','one')
    bad_covariance <- probe
    bad_covariance[[1]]$U['two','two'] <- 0
    production_rejects <- c(
      nine_PVs=s09_expect_rejection(s09_d1_from_per_pv(
        bad_incomplete,c('one','two'),crosscheck=FALSE)),
      absent_coefficient=s09_expect_rejection(s09_d1_from_per_pv(
        bad_missing,c('one','two'),crosscheck=FALSE)),
      duplicated_constraint=s09_expect_rejection(s09_d1_from_per_pv(
        probe,bad_duplicate,crosscheck=FALSE)),
      singular_covariance=s09_expect_rejection(s09_d1_from_per_pv(
        bad_covariance,c('one','two'),crosscheck=FALSE)))
    record('production_D1_four_negative_controls',
           all(production_rejects),
           'Missing PV, absent/duplicated constraint, and singular U rejected.')
    # BH/BY tests with zeros, tied p-values and upper-end boundary.
    v48 <- abs(sin(seq_len(48)*1.713))
    v48[1:8] <- c(0,.001,.001,.004,.017,.05,.5,1)
    v9 <- c(.3,.001,.2,.01,.01,1,0,.7,.06)
    fdr_list <- list(); ix <- 0L
    for(family in c('primary_48','secondary_9')) {
      p <- if(family=='primary_48') v48 else v9
      bh <- s09_manual_fdr(p,'BH'); by <- s09_manual_fdr(p,'BY')
      bh_ref <- stats::p.adjust(p,'BH'); by_ref <- stats::p.adjust(p,'BY')
      record(paste0('independent_BH_BY_',family),
             s09_close(bh,bh_ref,1e-12) &&
               s09_close(by,by_ref,1e-12) &&
               all(by>=bh-1e-12) &&
               all(diff(bh[order(p)])>=-1e-12) &&
               all(diff(by[order(p)])>=-1e-12),
             'Artificial p-values; independent algorithm equals base R.')
      ix <- ix+1L
      fdr_list[[ix]] <- data.frame(family=family,hypotheses=length(p),
                                   mock_BH_discoveries=sum(bh<=alpha),mock_BY_discoveries=sum(by<=alpha),
                                   max_BH_diff=max(abs(bh-bh_ref)),max_BY_diff=max(abs(by-by_ref)),
                                   status='PASS',stringsAsFactors=FALSE)
    }
    fdr_cases <- do.call(rbind,fdr_list)
    # Reporting must fail closed if one hypothesis disappears, duplicates,
    # becomes invalid, or is introduced outside the prespecified family.
    pid <- c('model','outcome','predictor')
    sid <- c('reduced_model','full_model','outcome')
    pmock <- primary[,pid,drop=FALSE]
    pmock$p_unadjusted <- seq(.001,.95,length.out=nrow(pmock))
    smock <- secondary[,sid,drop=FALSE]
    smock$p_unadjusted <- seq(.001,.9,length.out=nrow(smock))
    pout <- s09_adjust_complete_family(primary,
                                       pmock[rev(seq_len(nrow(pmock))),,drop=FALSE],pid,'primary_48')
    sout <- s09_adjust_complete_family(secondary,
                                       smock[rev(seq_len(nrow(smock))),,drop=FALSE],sid,'secondary_9')
    record('hypothesis_family_complete_keyed_alignment',
           nrow(pout)==48L && nrow(sout)==9L &&
             s09_close(pout$p_unadjusted,pmock$p_unadjusted) &&
             s09_close(sout$p_unadjusted,smock$p_unadjusted),
           'Complete families keyed by IDs; no position-only joining.')
    duplicate <- pmock; duplicate[2,pid] <- duplicate[1,pid]
    badna <- pmock; badna$p_unadjusted[1] <- NA_real_
    badrange <- pmock; badrange$p_unadjusted[1] <- 1.2
    unexpected <- rbind(pmock,pmock[1,,drop=FALSE]);
    unexpected$predictor[nrow(unexpected)] <- 'not_approved'
    negative_fdr <- c(
      missing=s09_expect_rejection(s09_adjust_complete_family(
        primary,pmock[-1,,drop=FALSE],pid,'primary_48')),
      duplicate=s09_expect_rejection(s09_adjust_complete_family(
        primary,duplicate,pid,'primary_48')),
      missing_p=s09_expect_rejection(s09_adjust_complete_family(
        primary,badna,pid,'primary_48')),
      invalid_p=s09_expect_rejection(s09_adjust_complete_family(
        primary,badrange,pid,'primary_48')),
      unexpected=s09_expect_rejection(s09_adjust_complete_family(
        primary,unexpected,pid,'primary_48')))
    record('five_fail_closed_FDR_family_negative_controls',all(negative_fdr),
           'Missing, duplicated, invalid and unapproved hypotheses are rejected.')
    # End-to-end SYNTHETIC reporting pipeline: generate named ten-PV inputs
    # for EVERY prespecified test, invoke the same single-term/D1 functions
    # downstream scripts will call, match by hypothesis ID and adjust p-values
    # across the COMPLETE 48 and nine families. Never use real PV outcomes here.
    integrated_rows <- list(); ii <- 0L
    for(fam in c('primary_48','secondary_9')) {
      inventory <- if(fam=='primary_48') primary else secondary
      ids <- if(fam=='primary_48') pid else sid
      raw <- inventory[,ids,drop=FALSE]
      raw$p_unadjusted <- NA_real_
      for(j in seq_len(nrow(inventory))) {
        x <- inventory[j,,drop=FALSE]
        joined <- if(fam=='primary_48') x$coefficient_names else
          x$full_U1_tested_coefficient_names
        cn <- strsplit(as.character(joined),' | ',fixed=TRUE)[[1L]]
        s09_stopif(length(cn)==as.integer(x$numerator_df) &&
                     !anyDuplicated(cn) && all(nzchar(cn)),
                   'Hypothesis-to-coefficient inventory mapping invalid.')
        artificial <- s09_artificial_pv_fits(cn,
                                             fixture_id=if(fam=='primary_48') j else (100+j),
                                             between_scale=1)
        if(length(cn)==1L) {
          s09_stopif(fam=='primary_48' &&
                       identical(x$test_type,'single_coefficient_BR'),
                     'Single constraint is outside approved single-term inventory.')
          p_value <- s09_single_from_per_pv(
            artificial,cn,s08$stage2_p2_pool_pvs,
            s08$stage2_p2_coefficient_inference,df_complete=79)
          method <- 'Barnard_Rubin_artificial'
        } else {
          s09_stopif(identical(x$test_type,'D1_joint'),
                     'Joint coefficient inventory has wrong test method.')
          test <- s09_d1_from_per_pv(artificial,cn,
                                     df_complete=79,crosscheck=TRUE)
          p_value <- test$p
          method <- 'D1_Reiter_artificial'
        }
        raw$p_unadjusted[j] <- p_value
        ii <- ii+1L
        integrated_rows[[ii]] <- data.frame(
          family=fam,hypothesis_number=j,test_type=method,
          numerator_df=length(cn),p_unadjusted_ARTIFICIAL=p_value,
          pipeline='synthetic_ten_PV_to_complete_family_BH_BY',
          stringsAsFactors=FALSE)
      }
      # Scramble the result order to expose positional-join mistakes.
      finished <- s09_adjust_complete_family(
        inventory,raw[rev(seq_len(nrow(raw))),,drop=FALSE],ids,fam)
      expected_bh <- stats::p.adjust(raw$p_unadjusted,method='BH')
      expected_by <- stats::p.adjust(raw$p_unadjusted,method='BY')
      record(paste0('complete_synthetic_pipeline_',fam),
             nrow(finished)==nrow(inventory) &&
               s09_close(finished$p_unadjusted,raw$p_unadjusted,1e-12) &&
               s09_close(finished$p_BH,expected_bh,1e-12) &&
               s09_close(finished$p_BY,expected_by,1e-12),
             'Ten-PV input -> BR/D1 -> ID matching -> complete-family BH/BY.')
    }
    integrated <- do.call(rbind,integrated_rows)
    record('integrated_57_synthetic_hypotheses_complete',
           nrow(integrated)==57L &&
             sum(integrated$family=='primary_48')==48L &&
             sum(integrated$family=='secondary_9')==9L &&
             sum(integrated$test_type=='Barnard_Rubin_artificial')==42L &&
             sum(integrated$test_type=='D1_Reiter_artificial')==15L &&
             all(is.finite(integrated$p_unadjusted_ARTIFICIAL)),
           '57 distinct construct/block tests; zero PISA outcome fits.')
    record('no_PISA_achievement_estimation_or_association_claims',
           identical(bundle$regressions_authorised,FALSE) &&
             identical(h08$substantive_models_authorised,FALSE),
           'Matrices and synthetic coefficient arrays only. No svyglm/lm.wfit on PV outcomes.')
    TRUE
  },error=function(e) {error_message <<- conditionMessage(e);FALSE})
  # Always attempt the source-manifest even on a later controlled failure.
  if(!is.null(sources) && !is.null(md5_before)) {
    present <- file.exists(sources)
    resolved_after <- vapply(sources,function(path)
      if(file.exists(path)) normalizePath(path,winslash='/',mustWork=TRUE)
      else NA_character_,character(1))
    md5_after <- vapply(sources,function(path)
      if(file.exists(path)) s09_readonly_md5(path) else NA_character_,character(1))
    good_path <- present & !is.na(resolved_after) &
      unname(resolved_before)==unname(resolved_after)
    good_md5 <- present & !is.na(md5_after) &
      unname(md5_before)==unname(md5_after)
    manifest <- data.frame(role=names(sources),path=unname(sources),
                           resolved_before=unname(resolved_before),
                           resolved_after=unname(resolved_after),
                           md5_before=unname(md5_before),md5_after=unname(md5_after),
                           unchanged=unname(good_path & good_md5),
                           stringsAsFactors=FALSE)
    tryCatch(record('all_protected_inputs_unchanged_during_Script09',
                    all(manifest$unchanged),
                    paste('Changed:',paste(manifest$role[!manifest$unchanged],collapse='; '))),
             error=function(e) {success <<- FALSE;
             error_message <<- conditionMessage(e)})
  }
  checked <- if(length(checks)) do.call(rbind,checks) else
    data.frame(check=character(),status=character(),note=character())
  if(!isTRUE(success) && !any(checked$status=='FAIL'))
    checked <- rbind(checked,data.frame(check='UNCAUGHT_VALIDATION_EXCEPTION',
                                        status='FAIL',note=error_message,stringsAsFactors=FALSE))
  csv_out(checked,'01_SCRIPT09_IMPLEMENTATION_CHECKS.csv')
  if(!is.null(manifest)) csv_out(manifest,'02_SCRIPT09_PROTECTED_SOURCE_MANIFEST.csv')
  if(!is.null(model_audit)) csv_out(model_audit,'03_MODEL_MATRIX_AND_DF_AUDIT_NOT_ESTIMATES.csv')
  if(!is.null(primary)) csv_out(primary,'04_PRIMARY_48_HYPOTHESES_NOT_RESULTS.csv')
  if(!is.null(secondary)) csv_out(secondary,'05_SECONDARY_9_HYPOTHESES_NOT_RESULTS.csv')
  if(!is.null(d1_cases)) csv_out(d1_cases,'06_ARTIFICIAL_D1_REITER_NUMERICAL_TESTS.csv')
  if(!is.null(fdr_cases)) csv_out(fdr_cases,'07_ARTIFICIAL_BH_BY_NUMERICAL_TESTS.csv')
  if(!is.null(df_policy)) csv_out(df_policy,'12_MODEL_SPECIFIC_DF_POLICY_REVIEW.csv')
  if(!is.null(family_policy)) csv_out(family_policy,'13_HYPOTHESIS_FAMILY_POLICY.csv')
  if(!is.null(integrated)) csv_out(integrated,'14_ARTIFICIAL_END_TO_END_REPORTING_TESTS.csv')
  if(!is.null(production_d1)) csv_out(production_d1,'15_PRODUCTION_SHAPED_D1_NUMERICAL_TESTS.csv')
  approved <- isTRUE(success) && nrow(checked)>0L &&
    all(checked$status=='PASS') && is.data.frame(manifest) &&
    all(manifest$unchanged) && is.data.frame(model_audit) &&
    nrow(model_audit)==53L && is.data.frame(primary) &&
    nrow(primary)==48L && is.data.frame(secondary) &&
    nrow(secondary)==9L && is.data.frame(d1_cases) &&
    nrow(d1_cases)==10L && is.data.frame(df_policy) &&
    nrow(df_policy)==53L && is.data.frame(family_policy) &&
    nrow(family_policy)==2L && is.data.frame(integrated) &&
    nrow(integrated)==57L && is.data.frame(production_d1) &&
    nrow(production_d1)==10L
  status <- if(approved) 'PASS_INFERENTIAL_TESTING_RULES_VALIDATION_ONLY'
  else 'FAIL_OR_INCOMPLETE_DO_NOT_ESTIMATE_ACHIEVEMENT'
  gates <- data.frame(
    gate=c('V24_current_model_handoff','Script08_Fay_BRR_and_PV_pooling',
           'Script09_Barnard_Rubin_coefficient_fixture',
           'Script09_D1_Reiter_independent_fixtures',
           'Script09_BH_BY_prespecified_families',
           'Publication_choice_of_complete_data_df',
           'Publication_model_specific_sparse_factor_diagnostics',
           'Moderation_interaction_specific_joint_inference',
           'HLM_two_level_weights_and_school_composition',
           'Source_extremes_and_measurement_sensitivities',
           'Substantive_achievement_model_estimation'),
    status=c(if(approved)'VALIDATED' else 'NOT_VALIDATED',
             'PRIOR_ACCEPTED_SCRIPT08_V12',
             if(approved)'FIXTURE_VALIDATED' else 'PENDING',
             if(approved)'FIXTURE_VALIDATED' else 'PENDING',
             if(approved)'ALGORITHMS_VALIDATED' else 'PENDING',
             'REQUIRES_RESEARCHER_REPORTING_POLICY_APPROVAL',
             'REQUIRES_MODEL_SPECIFIC_REVIEW',
             'PENDING_SEPARATE_MODERATION_VALIDATION',
             'PENDING_SEPARATE_MULTILEVEL_VALIDATION',
             'PENDING_PRESPECIFIED_SENSITIVITY_CHECKS',
             'NOT_AUTHORISED_BY_SCRIPT09'),stringsAsFactors=FALSE)
  csv_out(gates,'11_NEXT_STAGE_REPORTING_AND_ESTIMATION_GATES.csv')
  if(approved) {
    # Only issue a current rules handoff after ALL synthetic and source checks.
    # Any failure at final readback unlinks the candidate handoff and prevents
    # subsequent scripts from treating the run as accepted.
    h08 <- readRDS(file.path(script08_run,
                             '06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds'))
    protected_manifest <- data.frame(
      role=names(sources),path=unname(sources),
      resolved_path=unname(resolved_before),
      md5=unname(md5_before),stringsAsFactors=FALSE)
    handoff <- list(version='script09_v1_2',status=status,
                    substantive_models_authorised=FALSE,
                    publication_df_policy_finalised=FALSE,
                    script09_source_path=script09_path,
                    script09_source_md5=unname(md5_before[['Script09_source']]),
                    script08_validation_handoff_path=file.path(script08_run,
                                                               '06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds'),
                    script08_validation_handoff_md5=unname(md5_before[['Script08_handoff']]),
                    script08_run=script08_run,
                    canonical_data_rds=h08$canonical_data_rds,
                    canonical_data_md5=h08$canonical_data_md5,
                    canonical_mapping=h08$canonical_mapping,
                    canonical_mapping_md5=h08$canonical_mapping_md5,
                    protected_source_manifest=protected_manifest,
                    primary_family=primary,secondary_family=secondary,
                    primary_inventory_md5=s09_object_md5(primary),
                    secondary_inventory_md5=s09_object_md5(secondary),
                    hypothesis_family_policy=family_policy,
                    df_policy_review=df_policy,
                    primary_FDR='BH_across_48_alpha_0.05',
                    primary_FDR_sensitivity='BY_across_48_alpha_0.05',
                    secondary_FDR='BH_across_9_alpha_0.05',
                    secondary_FDR_sensitivity='BY_across_9_alpha_0.05',
                    coefficient_reference='Barnard_Rubin_df_complete_79_PROVISIONAL',
                    coefficient_sensitivity=c('Barnard_Rubin_model_residual_degf',
                                              'Rubin_large_sample'),
                    joint_reference='D1_Reiter_df_complete_79_PROVISIONAL',
                    ten_PVs=10L,replicate_weights=80L,Fay_rho=0.5,
                    warning=paste('Validation-only. Final df policy, moderation, HLM,',
                                  'model-specific sensitivities and substantive estimation',
                                  'require separate approval.'))
    handoff_name <- '08_INFERENTIAL_TESTING_RULES_HANDOFF_NOT_MODEL_RESULTS.rds'
    out_handoff <- file.path(out,handoff_name)
    candidate_ok <- tryCatch({
      rds_out(handoff,handoff_name)
      reloaded <- s09_load_rules_handoff(out_handoff,
                                         reconstruct_v24_masks=TRUE)
      s09_stopif(identical(reloaded$version,'script09_v1_2') &&
                   identical(reloaded$substantive_models_authorised,FALSE),
                 'Saved rules handoff failed independent readback.')
      TRUE
    },error=function(e) {
      error_message <<- conditionMessage(e)
      FALSE
    })
    if(isTRUE(candidate_ok)) {
      record('Script09_13_source_locked_rules_handoff_rebuilt',TRUE,
             'All source hashes and saved v2.4 masks independently verified.')
    } else {
      if(file.exists(out_handoff)) unlink(out_handoff)
      approved <- FALSE
      status <- 'FAIL_OR_INCOMPLETE_DO_NOT_ESTIMATE_ACHIEVEMENT'
      checks[[length(checks)+1L]] <- data.frame(
        check='Script09_final_rules_handoff_readback',status='FAIL',
        note=error_message,stringsAsFactors=FALSE)
    }
    checked <- do.call(rbind,checks)
    # Only this run's generated check audit is updated after final readback.
    utils::write.csv(checked,file.path(out,'01_SCRIPT09_IMPLEMENTATION_CHECKS.csv'),
                     row.names=FALSE,na='',fileEncoding='UTF-8')
    if(!approved) {
      gates$status[gates$gate=='V24_current_model_handoff'] <- 'NOT_VALIDATED'
      gates$status[grepl('^Script09_',gates$gate)] <- 'PENDING'
      utils::write.csv(gates,file.path(out,
                                       '11_NEXT_STAGE_REPORTING_AND_ESTIMATION_GATES.csv'),
                       row.names=FALSE,na='',fileEncoding='UTF-8')
    }
  }
  
  lines <- c(
    'PISA 2022 THAILAND — SCRIPT 09 v1.2: INFERENTIAL RULES VALIDATION',
    paste('STATUS:',status),
    paste('OUTPUT:',out),
    paste('PASS:',sum(checked$status=='PASS'),'FAIL:',sum(checked$status=='FAIL')),
    paste('Current model/outcome matrix audits:',
          if(is.data.frame(model_audit))nrow(model_audit) else 0),
    paste('Primary hypotheses:',if(is.data.frame(primary))nrow(primary) else 0),
    paste('Secondary hypotheses:',if(is.data.frame(secondary))nrow(secondary) else 0),
    paste('Artificial D1 test cases:',if(is.data.frame(d1_cases))nrow(d1_cases) else 0),
    'Design: 10 PVs; final student weight; 80 Fay-BRR replicates; rho=.5.',
    'D1/Reiter versus mitml and Barnard-Rubin rules tested on artificial coefficients.',
    'FDR: BH primary and BY sensitivity, in separate 48- and 9-test families.',
    'DF convention is a provisional reporting rule pending final approval.',
    paste('Production D1 revalidation cases:',
          if(is.data.frame(production_d1))nrow(production_d1) else 0),
    paste('End-to-end synthetic hypotheses:',
          if(is.data.frame(integrated))nrow(integrated) else 0),
    'The complete 13-input provenance manifest is revalidated at rules handoff readback.',
    'NO substantive regression, moderation, HLM or causal estimate produced.',
    'Substantive modelling remains subject to a separate authorisation gate.',
    paste('ERROR:',if(nzchar(error_message))error_message else 'none'),
    paste('SECONDS:',round(as.numeric(difftime(Sys.time(),started,units='secs')),1)))
  writeLines(lines,file.path(out,'09_RUN_SUMMARY_AND_LIMITS.txt'))
  writeLines(capture.output(utils::sessionInfo()),
             file.path(out,'10_R_SESSION_INFO.txt'))
  cat(paste(lines,collapse='\n'),'\n')
  if(!identical(status,'PASS_INFERENTIAL_TESTING_RULES_VALIDATION_ONLY'))
    stop('Script 09 validation failed. Inspect run output: ',out,call.=FALSE)
  invisible(list(status=status,output_dir=out,checks=checked,
                 primary=primary,secondary=secondary,gates=gates))
}

# Source runs the validation once. Set FALSE in the sourcing environment to
# load functions only, e.g. before a subsequent researcher-authorised script.
if (!exists('RUN_SCRIPT09_AUTOMATICALLY',inherits=FALSE) ||
    isTRUE(RUN_SCRIPT09_AUTOMATICALLY)) {
  script09_results <- run_stage2_script09()
}
