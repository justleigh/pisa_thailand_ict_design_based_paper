# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 10 v2.1.1 (19 November 2026)
# PRIMARY DESIGN-BASED REGRESSION: SOURCE-LOCKED PREFLIGHT / REVIEW-GATED FITTING
# =============================================================================
# PURPOSE
#   A. Recheck the accepted Script 08 v1.2 v2.4 catalogue (83 PASS) and Script
#      09 v1.2 inferential rules (81 PASS), without rerunning archived audits.
#   B. Preflight exactly I1/O1/C1 x MATH/READ/SCIE and U1 x all three domains
#      on the approved n=7354 common sample. No regression fits in preflight.
#   C. Require a separately reviewed, source-bound policy approval AND an
#      explicit estimation token before estimating any PISA achievement model.
#   D. Fit each outcome separately across all 10 plausible values and all 80
#      Fay-BRR replicates; cross-check FULL covariance and pooled covariance
#      with survey and mitools; test the exact Script 09 hypothesis families.
#   E. Independently reconcile EVERY selected source predictor with the latest
#      274-variable measurement-governance register, without changing the
#      separate G01–G16 model-membership approvals. Save read-only caveats for
#      in-school/out-of-school, moderation, school-level HLM and sensitivities.
#   F. Audit factor-level weighted/cluster/replicate support and export
#      aggregate-only research diagnostics and REVIEW-GATED results.
#
# NOT AUTHORISED BY THIS SCRIPT
#   Causal effects, RF-derived effect sizes, automatic imputation, new predictor
#   selection, HLM, moderation, new model specifications, altered masks, final
#   publication acceptance, or automatic initiation of later analytical scripts.
#
# DEFAULT EXECUTION IN RSTUDIO: Source -> PREFLIGHT ONLY. The source has no
# automatic estimation path. To import functions without starting preflight:
#   RUN_SCRIPT10_AUTOMATICALLY <- FALSE
#   source('scripts/2022/06_inferential_modeling/10_primary_design_based_regression_and_diagnostics.R')
#
# Explicit preflight (if sourced definition-only):
#   run_stage2_script10(mode='preflight')
#
# Later, ONLY after examining the preflight and completing the policy CSV:
#   run_stage2_script10(mode='estimate',
#     preflight_run='<EXACT_APPROVED_PREFLIGHT_RUN_DIRECTORY>',
#     policy_csv='data/private/metadata/2022/stage2_script10_reporting_policy_approved.csv',
#     authorisation='I_AUTHORISE_SCRIPT10_V24_DESIGN_BASED_ESTIMATION')
#
# Source data, original Script 07, Script 08/09 archives and approved metadata
# are read-only. Every run gets a new directory; failed runs retain diagnostics
# but MUST NOT issue an accepted handoff or final research conclusions.
# Packages: survey, mitools, mitml. No automatic package installation.
# =============================================================================

s10_assert <- function(ok, what) {
  if (!isTRUE(ok)) stop(paste0('SCRIPT10 CONTROLLED STOP: ', what), call.=FALSE)
  invisible(TRUE)
}
s10_md5 <- function(path) {
  s10_assert(is.character(path) && length(path)==1L && !is.na(path) &&
               file.exists(path), paste('Protected file missing:',path))
  unname(tools::md5sum(path))
}
s10_equal <- function(x,y,tol=1e-8) {
  is.numeric(x) && is.numeric(y) && identical(dim(x),dim(y)) &&
    length(x)==length(y) && all(is.finite(x)) && all(is.finite(y)) &&
    isTRUE(all.equal(unname(x),unname(y),tolerance=tol,
                     check.attributes=FALSE))
}
s10_sha_object <- function(x) {
  tmp <- tempfile('s10_object_',fileext='.rds')
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(x,tmp,version=3,compress=FALSE)
  s10_md5(tmp)
}
s10_source_path <- function(name) file.path(
  'scripts/2022/06_inferential_modeling',name)

s10_inputs <- function(script08_run,script09_run,script10_path) {
  c(Script10_source=script10_path,
    Script09_source=s10_source_path('09_inferential_testing_reporting_validation.R'),
    Script08_source=s10_source_path('08_design_based_regression_functions_validation.R'),
    Script07_source=s10_source_path('07_model_specification_implementation_pre_estimation_audit.R'),
    Script08_handoff=file.path(script08_run,
                               '06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds'),
    Script09_handoff=file.path(script09_run,
                               '08_INFERENTIAL_TESTING_RULES_HANDOFF_NOT_MODEL_RESULTS.rds'),
    Script08_checks=file.path(script08_run,'01_SCRIPT08_IMPLEMENTATION_CHECKS.csv'),
    Script08_manifest=file.path(script08_run,'03_READ_ONLY_SOURCE_MANIFEST.csv'),
    Script09_checks=file.path(script09_run,'01_SCRIPT09_IMPLEMENTATION_CHECKS.csv'),
    Script09_manifest=file.path(script09_run,'02_SCRIPT09_PROTECTED_SOURCE_MANIFEST.csv'),
    Script09_df_policy=file.path(script09_run,'12_MODEL_SPECIFIC_DF_POLICY_REVIEW.csv'),
    Script09_family_policy=file.path(script09_run,'13_HYPOTHESIS_FAMILY_POLICY.csv'),
    Script09_primary_inventory=file.path(script09_run,'04_PRIMARY_48_HYPOTHESES_NOT_RESULTS.csv'),
    Script09_secondary_inventory=file.path(script09_run,'05_SECONDARY_9_HYPOTHESES_NOT_RESULTS.csv'),
    Working_blocks_register='data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv')
}

s10_plan <- function() {
  basis <- data.frame(
    model=c('I1_in_school_core','O1_out_of_school_core',
            'C1_combined_ict_core','U1_complete_in_out_union'),
    analysis_role=c('primary_in_school','primary_out_of_school',
                    'primary_combined_ict','secondary_U1_common_sample'),
    approved_n=c(7623L,7600L,7269L,7354L),stringsAsFactors=FALSE)
  out <- do.call(rbind,lapply(c('MATH','READ','SCIE'), function(dom) {
    data.frame(basis, outcome=dom,comparison=ifelse(
      basis$model=='U1_complete_in_out_union',
      'full_I1_O1_union_nested_block',''),stringsAsFactors=FALSE)
  }))
  rownames(out) <- NULL
  out
}

s10_load_upstream <- function(paths) {
  s10_assert(all(file.exists(paths)),paste('Missing inputs:',
                                           paste(names(paths)[!file.exists(paths)],collapse=', ')))
  env08 <- new.env(parent=globalenv())
  assign('RUN_SCRIPT08_AUTOMATICALLY',FALSE,envir=env08)
  sys.source(paths[['Script08_source']],envir=env08)
  env09 <- new.env(parent=globalenv())
  assign('RUN_SCRIPT09_AUTOMATICALLY',FALSE,envir=env09)
  sys.source(paths[['Script09_source']],envir=env09)
  needed08 <- c('stage2_p2_load_v24_validated_bundle',
                'stage2_p2_assert_approved_frame','stage2_p2_preflight',
                'stage2_p2_survey_design','stage2_p2_fit_approved_model',
                'stage2_p2_mitools_crosscheck','stage2_p2_coefficient_inference')
  needed09 <- c('s09_load_rules_handoff','s09_d1_from_per_pv',
                's09_adjust_complete_family')
  s10_assert(all(vapply(needed08,function(nm) is.function(env08[[nm]]),logical(1))) &&
               all(vapply(needed09,function(nm) is.function(env09[[nm]]),logical(1))),
             'Validated Script 08/09 functions are missing.')
  h09 <- env09$s09_load_rules_handoff(paths[['Script09_handoff']],
                                      reconstruct_v24_masks=TRUE)
  current <- env08$stage2_p2_load_v24_validated_bundle(paths[['Script08_handoff']])
  h08 <- current$validation_handoff
  b <- current$bundle
  s10_assert(identical(h08$script08_version,'v1.2') &&
               identical(h08$status,'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
               identical(h09$version,'script09_v1_2') &&
               identical(h09$status,'PASS_INFERENTIAL_TESTING_RULES_VALIDATION_ONLY') &&
               identical(h09$substantive_models_authorised,FALSE) &&
               identical(h09$publication_df_policy_finalised,FALSE) &&
               identical(b$specifications$version,'script08_v1_2_v24_masks') &&
               identical(b$regressions_authorised,FALSE),
             'The current source-controlled handoffs are not compatible.')
  s10_assert(identical(h09$script08_validation_handoff_path,
                       unname(paths[['Script08_handoff']])) &&
               identical(h09$canonical_data_md5,h08$canonical_data_md5) &&
               identical(h09$canonical_mapping_md5,h08$canonical_mapping_md5),
             'Script 08/09 lineage mismatch.')
  s10_assert(identical(h08$canonical_data_md5,
                       '0bc0acaa5df72ef57b307727568261b2') &&
               identical(h08$canonical_mapping_md5,
                         'a824fcaca7c95a8b9a72fc7f77911c99'),
             'Source data/mapping is not the approved corrected v2.4 lineage.')
  list(env08=env08,env09=env09,h08=h08,h09=h09,
       bundle=b,extract=current$extract_model_frame)
}

s10_frame <- function(loaded, model, outcome, comparison='') {
  spec <- loaded$bundle$specifications$formulas[[model]]
  s10_assert(!is.null(spec) && outcome %in% spec$allowed_outcomes,
             paste('Unapproved model–outcome:',model,outcome))
  cmp <- if (nzchar(comparison)) comparison else NULL
  d <- loaded$extract(loaded$bundle,model,outcome,comparison=cmp)
  loaded$env08$stage2_p2_assert_approved_frame(
    loaded$bundle,d,model,outcome,comparison=cmp)
  d
}

s10_term_map <- function(pf) {
  data.frame(coefficient=pf$coefficients,
             term=c('(Intercept)',pf$term_labels)[pf$assign+1L],
             stringsAsFactors=FALSE)
}

s10_check_inventory <- function(loaded,plan) {
  primary <- loaded$h09$primary_family
  secondary <- loaded$h09$secondary_family
  s10_assert(nrow(primary)==48L && nrow(secondary)==9L &&
               sum(primary$test_type=='single_coefficient_BR')==42L &&
               sum(primary$test_type=='D1_joint')==6L &&
               all(primary$family=='primary_48') &&
               all(secondary$family=='secondary_9'),
             'Script 09 approved hypothesis family differs from validation.')
  details <- list(); k <- 0L
  for (i in seq_len(nrow(plan))) {
    model <- plan$model[i]; dom <- plan$outcome[i]
    frame <- s10_frame(loaded,model,dom,plan$comparison[i])
    spec <- loaded$bundle$specifications$formulas[[model]]
    pf <- loaded$env08$stage2_p2_preflight(frame,spec$source_variables,dom)
    tm <- s10_term_map(pf)
    if (model!='U1_complete_in_out_union') {
      these <- primary[primary$model==model & primary$outcome==dom,,drop=FALSE]
      s10_assert(nrow(these)==if(model=='C1_combined_ict_core')8L else 4L,
                 paste('Unexpected primary family count:',model,dom))
      for (j in seq_len(nrow(these))) {
        r <- these[j,,drop=FALSE]
        cols <- tm$coefficient[tm$term==r$predictor]
        locked <- strsplit(as.character(r$coefficient_names),' | ',fixed=TRUE)[[1L]]
        s10_assert(identical(cols,locked) &&
                     length(cols)==r$numerator_df &&
                     identical(r$test_type,if(length(cols)==1L)
                       'single_coefficient_BR' else 'D1_joint'),
                   paste('Primary coefficients changed:',model,dom,r$predictor))
        k <- k+1L
        details[[k]] <- data.frame(family='primary_48',model=model,outcome=dom,
                                   hypothesis=r$predictor,n_restrictions=length(cols),
                                   coefficient_names=paste(cols,collapse=' | '),
                                   status='LOCKED_RESTRICTIONS_VERIFIED',stringsAsFactors=FALSE)
      }
    } else {
      these <- secondary[secondary$full_model==model &
                           secondary$outcome==dom,,drop=FALSE]
      s10_assert(nrow(these)==3L,'Missing secondary comparisons.')
      for(j in seq_len(nrow(these))) {
        r <- these[j,,drop=FALSE]
        names_locked <- strsplit(as.character(r$full_U1_tested_coefficient_names),
                                 ' | ',fixed=TRUE)[[1L]]
        s10_assert(length(names_locked)==r$numerator_df &&
                     !anyDuplicated(names_locked) &&
                     all(names_locked %in% tm$coefficient) &&
                     identical(r$common_n,7354L),
                   paste('Incorrect U1 coefficient restrictions:',dom,r$reduced_model))
        reduced <- s10_frame(loaded,r$reduced_model,dom,plan$comparison[i])
        pf_red <- loaded$env08$stage2_p2_preflight(
          reduced,loaded$bundle$specifications$formulas[[r$reduced_model]]$source_variables,dom)
        s10_assert(identical(as.character(reduced$student_id),
                             as.character(frame$student_id)) &&
                     all(colnames(pf_red$x) %in% colnames(pf$x)) &&
                     s10_equal(pf_red$x,pf$x[,colnames(pf_red$x),drop=FALSE],1e-12) &&
                     identical(names_locked,
                               colnames(pf$x)[!colnames(pf$x) %in% colnames(pf_red$x)]),
                   paste('U1 nested-model matrix differs from locked inventory:',dom,r$reduced_model))
        k <- k+1L
        details[[k]] <- data.frame(family='secondary_9',model=model,outcome=dom,
                                   hypothesis=paste(r$reduced_model,'vs',model),
                                   n_restrictions=length(names_locked),
                                   coefficient_names=paste(names_locked,collapse=' | '),
                                   status='LOCKED_RESTRICTIONS_VERIFIED',stringsAsFactors=FALSE)
      }
    }
  }
  out <- do.call(rbind,details)
  s10_assert(nrow(out)==57L && sum(out$family=='primary_48')==48L &&
               sum(out$family=='secondary_9')==9L,
             'Not all 57 hypothesis restrictions were verified.')
  out
}

s10_preflight_one <- function(loaded,row) {
  model <- row$model; dom <- row$outcome; cmp <- row$comparison
  d <- s10_frame(loaded,model,dom,cmp)
  spec <- loaded$bundle$specifications$formulas[[model]]
  pf <- loaded$env08$stage2_p2_preflight(d,spec$source_variables,dom)
  rhs <- stats::model.matrix(stats::reformulate(spec$source_variables),d)
  s10_assert(identical(colnames(rhs),colnames(pf$x)) &&
               s10_equal(rhs,pf$x,1e-12),
             paste('Approved model-matrix discrepancy:',model,dom))
  n <- nrow(d); p <- ncol(pf$x)
  s10_assert(n==row$approved_n && qr(pf$x)$rank==p &&
               length(unique(as.character(d$student_id)))==n,
             paste('Approved model rows/rank/IDs changed:',model,dom))
  design <- loaded$env08$stage2_p2_survey_design(d)
  design_df <- as.numeric(survey::degf(design))
  s10_assert(s10_equal(design_df,79) && p>1L && 79-(p-1)>4,
             paste('Unexpected survey-design/model residual df:',model,dom))
  w <- as.numeric(d$W_FSTUWT)
  rep_mat <- as.matrix(d[loaded$env08$stage2_p2_rep_columns()])
  s10_assert(ncol(rep_mat)==80L &&
               all(is.finite(rep_mat) & rep_mat>=0) &&
               all(colSums(rep_mat)>0), 'Invalid replicate weights.')
  # A positive replicate-weight count is insufficient to establish full rank:
  # actually check the transformed design matrix under EVERY replicate.
  rep_ranks <- vapply(seq_len(80L),function(j) {
    pos <- rep_mat[,j]>0
    if (sum(pos)<p) return(0L)
    qr(sweep(pf$x[pos,,drop=FALSE],1L,sqrt(rep_mat[pos,j]),'*'),
       tol=1e-7)$rank
  },integer(1))
  s10_assert(all(rep_ranks==p),
             paste('At least one replicate-weight fit will lose model rank:',model,dom))
  rep_positive_students <- colSums(rep_mat>0)
  schids <- as.character(d$school_id)
  rep_positive_schools <- vapply(seq_len(80L),function(j)
    length(unique(schids[rep_mat[,j]>0])),integer(1))
  rep_effective_n <- colSums(rep_mat)^2/colSums(rep_mat^2)
  rep_school_concentration <- vapply(seq_len(80L),function(j) {
    sch_weight <- rowsum(rep_mat[,j],schids,reorder=FALSE)
    max(sch_weight)/sum(sch_weight)
  },numeric(1))
  s10_assert(all(is.finite(rep_effective_n)&rep_effective_n>0) &&
               all(rep_positive_schools>0) &&
               all(is.finite(rep_school_concentration)),
             paste('Replicate-weight support diagnostics failed:',model,dom))
  # Weighted centre/scale used ONLY as a numerical conditioning diagnostic.
  X <- pf$x[,colnames(pf$x)!='(Intercept)',drop=FALSE]
  wn <- w/sum(w)
  centre <- colSums(X*wn)
  Xc <- sweep(X,2L,centre,'-')
  scale <- sqrt(colSums(Xc^2*wn))
  s10_assert(all(is.finite(scale) & scale>0), 'A predictor has zero weighted variance.')
  Xs <- sweep(Xc,2L,scale,'/')
  eigenvalues <- eigen(crossprod(Xs,Xs*wn),symmetric=TRUE,
                       only.values=TRUE)$values
  s10_assert(all(is.finite(eigenvalues)) && min(eigenvalues)>0,
             'Weighted predictor correlation is numerically singular.')
  # Variable-level support and school-level consistency are audited separately.
  factors <- spec$source_variables[vapply(d[spec$source_variables],
                                          is.factor,logical(1))]
  counts <- unlist(lapply(factors,function(z)
    as.numeric(table(d[[z]],useNA='no'))),use.names=FALSE)
  schoolvars <- grep('^(sc_|scdv_)',spec$source_variables,value=TRUE)
  inconsistent <- vapply(schoolvars,function(z) {
    all_by <- split(as.character(d[[z]]),as.character(d$school_id))
    any(vapply(all_by,function(a) length(unique(a[!is.na(a)]))>1L,logical(1)))
  },logical(1))
  s10_assert(!any(inconsistent),
             paste('School-level measurement differs within school:',
                   paste(names(inconsistent)[inconsistent],collapse=', ')))
  sw <- as.numeric(rowsum(w,as.character(d$school_id),reorder=FALSE))
  parent <- loaded$bundle$analysis_view
  total_mass <- sum(parent$W_FSTUWT)
  data.frame(model=model,outcome=dom,analysis_role=row$analysis_role,
             sample_type=if(nzchar(cmp)) 'U1_common_7354' else 'model_specific',
             n_students=n,n_schools=pf$schools,n_source_predictors=length(spec$source_variables),
             coefficient_columns=p,matrix_rank=qr(pf$x)$rank,
             survey_design_df=design_df,model_residual_df=design_df-(p-1L),
             weighted_mass=sum(w),weighted_mass_share_of_v24=sum(w)/total_mass,
             unweighted_retention_share=n/nrow(parent),
             kish_effective_student_n=sum(w)^2/sum(w^2),
             kish_effective_school_weight_n=sum(sw)^2/sum(sw^2),
             largest_school_weight_share=max(sw)/sum(sw),
             weight_min=min(w),weight_max=max(w),
             min_replicate_rank=min(rep_ranks),n_replicates_rank_deficient=sum(rep_ranks<p),
             min_replicate_positive_students=min(rep_positive_students),
             min_replicate_positive_schools=min(rep_positive_schools),
             min_replicate_kish_effective_student_n=min(rep_effective_n),
             max_replicate_school_weight_share=max(rep_school_concentration),
             replicate_school_support_below_100_REVIEW=any(rep_positive_schools<100L),
             weighted_predictor_condition_number=sqrt(max(eigenvalues)/min(eigenvalues)),
             factor_level_cells=length(counts),
             smallest_factor_level_n=if(length(counts))min(counts) else NA_integer_,
             n_factor_levels_under_30_REVIEW=if(length(counts))sum(counts<30L) else 0L,
             n_school_variables=length(schoolvars),school_inconsistency_count=sum(inconsistent),
             plausible_values=10L,replicate_weights=80L,
             status='PASS_STRUCTURAL_PREFLIGHT_REVIEW_REQUIRED',stringsAsFactors=FALSE)
}

# MODEL-SPECIFIC MEASUREMENT GOVERNANCE: this is a READ-ONLY crosswalk, not
# automated selection. Script 06/G01–G16 and the checksum-locked Script 08/09
# specifications alone determine model membership. Screening-register phrases
# such as "inferential inclusion not approved" are not contradictory substantive
# model decisions; they denote the separate candidate-review stage.
#
# Explicitly test provenance, unique identifiers, raw RDS native class and
# availability for every selected student/school predictor in I1/O1/C1/U1.
# Preserve the exact source-measurement qualifications and open checks for
# subsequent researcher review and the downstream sensitivity/HLM handoff.
s10_native_type <- function(x) {
  if (is.ordered(x)) 'ORDERED_FACTOR' else if (is.factor(x)) 'FACTOR'
  else if (is.numeric(x)) 'NUM' else toupper(class(x)[1L])
}

s10_measurement_governance_crosswalk <- function(loaded, paths, plan) {
  register_path <- unname(paths[['Working_blocks_register']])
  s10_assert(length(register_path)==1L && file.exists(register_path),
             'The canonical 274-variable working-block register is unavailable.')
  reg <- utils::read.csv(register_path, stringsAsFactors=FALSE,
                         check.names=FALSE, colClasses='character',
                         na.strings=character(0), fileEncoding='UTF-8')
  required <- c('original_pisa_code','cleaned_variable','measurement_level',
                'learning_context','approved_working_primary_block','classification_status',
                'verified_cleaned_data_type','rds_availability',
                'review_source_decision_status','measurement_review_status',
                'inferential_eligibility','proposed_inferential_role',
                'default_model_representation','model_context_class',
                'model_context_qualification','review_source_measurement_qualification',
                'model_specific_measurement_caution','open_check_before_model',
                'priority_gate','known_construct_overlap')
  s10_assert(all(required %in% names(reg)),
             paste('The 274-register schema has changed:',
                   paste(setdiff(required,names(reg)),collapse=', ')))
  s10_assert(nrow(reg)==274L && !anyNA(reg$cleaned_variable) &&
               !anyDuplicated(reg$cleaned_variable) &&
               !anyDuplicated(reg$original_pisa_code) &&
               length(unique(reg$approved_working_primary_block))==7L &&
               sum(reg$measurement_level=='Student level')==139L &&
               sum(reg$measurement_level=='School level')==135L,
             '274-register identity, seven-block or student/school counts changed.')
  held <- reg[grepl('Held',reg$rds_availability,fixed=TRUE),,drop=FALSE]
  s10_assert(nrow(held)==1L &&
               identical(held$original_pisa_code,'PERSEVAGR') &&
               identical(held$cleaned_variable,'stdv_perseverance_agreement_self'),
             'Historical PERSEVAGR availability/hold status differs from approval.')
  dat_path <- loaded$h08$canonical_data_rds
  s10_assert(is.character(dat_path) && length(dat_path)==1L &&
               file.exists(dat_path) && identical(s10_md5(dat_path),
                                                  loaded$h08$canonical_data_md5),
             'Measurement crosswalk is not using the validated v2.4 RDS.')
  raw <- readRDS(dat_path)
  s10_assert(is.data.frame(raw) && nrow(raw)==8096L,
             'Current v2.4 raw measurement frame is invalid.')
  primary_vars <- unique(as.character(loaded$h09$primary_family$predictor))
  s10_assert(length(primary_vars)==10L,
             'The approved ten distinct primary ICT candidate terms changed.')
  models <- unique(as.character(plan$model))
  records <- list(); idx <- 0L
  for (model in models) {
    approved_vars <- as.character(
      loaded$bundle$specifications$formulas[[model]]$source_variables)
    s10_assert(length(approved_vars)>0L && !anyDuplicated(approved_vars),
               paste('Invalid source model membership:',model))
    for (v in approved_vars) {
      idx <- idx+1L
      j <- match(v,reg$cleaned_variable)
      r <- if (!is.na(j)) reg[j,,drop=FALSE] else
        as.data.frame(setNames(rep(list(NA_character_),ncol(reg)),names(reg)),
                      stringsAsFactors=FALSE)
      rds_present <- v %in% names(raw)
      native <- if(rds_present) s10_native_type(raw[[v]]) else 'ABSENT'
      declared <- as.character(r$verified_cleaned_data_type)
      class_ok <- isTRUE(!is.na(declared) && identical(declared,native))
      reg_present <- !is.na(j)
      availability_ok <- reg_present && rds_present &&
        identical(as.character(r$rds_availability),
                  'Present in reviewed modelling RDS')
      declared_level <- as.character(r$measurement_level)
      apparent_level <- if(grepl('^(sc_|scdv_)',v)) 'School level' else
        'Student level'
      level_ok <- reg_present && identical(declared_level,apparent_level)
      tag <- as.character(r$priority_gate)
      eligibility <- as.character(r$inferential_eligibility)
      selection_status <- as.character(r$classification_status)
      hold_or_block <- reg_present && (
        identical(tag,'BLOCKING') ||
          grepl('HOLD',eligibility,fixed=TRUE) ||
          grepl('HOLD',selection_status,fixed=TRUE))
      fatal <- !reg_present || !availability_ok || !class_ok ||
        !level_ok || hold_or_block
      conditional <- reg_present && (
        tag %in% c('HIGH','MEDIUM') ||
          grepl('CONDITIONAL',eligibility,fixed=TRUE) ||
          nzchar(trimws(as.character(r$open_check_before_model))))
      descriptive <- as.character(r$review_source_measurement_qualification)
      idx_model <- match(model,plan$model)
      prim <- v %in% primary_vars &&
        model != 'U1_complete_in_out_union' &&
        any(loaded$h09$primary_family$model==model &
              loaded$h09$primary_family$predictor==v)
      records[[idx]] <- data.frame(
        model=model,analysis_role=plan$analysis_role[[idx_model]],
        cleaned_variable=v, original_pisa_code=as.character(r$original_pisa_code),
        measurement_level=declared_level,
        learning_context=as.character(r$learning_context),
        working_block=as.character(r$approved_working_primary_block),
        primary_ICT_hypothesis_in_this_model=prim,
        model_membership_authority='Approved Script06 G01-G16 via validated Script08 catalogue',
        candidate_register_is_not_final_model_approval=TRUE,
        register_candidate_classification=selection_status,
        register_inferential_eligibility=eligibility,
        measurement_review_status=as.character(r$measurement_review_status),
        source_measurement_decision=as.character(r$review_source_decision_status),
        source_measurement_qualification=descriptive,
        original_default_representation=as.character(r$default_model_representation),
        model_context_class=as.character(r$model_context_class),
        model_context_qualification=as.character(r$model_context_qualification),
        model_specific_measurement_caution=
          as.character(r$model_specific_measurement_caution),
        open_check_before_model=as.character(r$open_check_before_model),
        known_construct_overlap=as.character(r$known_construct_overlap),
        priority_gate=tag,rds_available=rds_present,
        register_present=reg_present,
        verified_native_class=declared,actual_v24_native_class=native,
        native_class_matches=class_ok,
        source_level_matches_prefix=level_ok,
        missing_raw_v24_n=if(rds_present) sum(is.na(raw[[v]])) else NA_integer_,
        review_required=conditional,
        validation_status=if(fatal) 'STOP_SOURCE_OR_HELD_MEASUREMENT' else
          if(conditional) 'RESEARCHER_MEASUREMENT_REVIEW_REQUIRED' else
            'ROUTINE_MEASUREMENT_CONTEXT_REVIEW',
        stringsAsFactors=FALSE)
    }
  }
  out <- do.call(rbind,records)
  s10_assert(nrow(out)==sum(vapply(models,function(z)
    length(loaded$bundle$specifications$formulas[[z]]$source_variables),
    integer(1))) &&
      !anyDuplicated(paste(out$model,out$cleaned_variable,sep='||')),
    'Selected-variable crosswalk omitted or duplicated a model member.')
  # Preserve flagged rows and exact approved source decisions. The register
  # cannot override, expand, drop or refit any validated predictor.
  list(crosswalk=out,
       review=out[out$validation_status!='ROUTINE_MEASUREMENT_CONTEXT_REVIEW',,
                  drop=FALSE],
       selected_source_variables=sort(unique(out$cleaned_variable)),
       n_source_models=length(models),
       register_checksum=s10_md5(register_path),
       all_selected_present=!any(out$validation_status==
                                   'STOP_SOURCE_OR_HELD_MEASUREMENT'))
}

# Summarise unresolved measurement qualifications for the later scripts. This
# inventory is review metadata only, never a model-selection algorithm.
s10_downstream_measurement_handoff <- function(governance) {
  x <- governance$crosswalk
  keep <- c('model','analysis_role','cleaned_variable','original_pisa_code',
            'measurement_level','learning_context','primary_ICT_hypothesis_in_this_model',
            'source_measurement_decision','source_measurement_qualification',
            'original_default_representation','model_context_class',
            'model_context_qualification','model_specific_measurement_caution',
            'open_check_before_model','known_construct_overlap','priority_gate',
            'review_required','validation_status')
  out <- x[,keep,drop=FALSE]
  out$downstream_use <- ifelse(out$measurement_level=='School level',
                               'Design-based school-context review; conditional HLM composition/weight checks',
                               'Design-based student-context review; conditional moderation/functional-form checks')
  out$authorised_to_change_model <- FALSE
  out$student_level_rows_present <- FALSE
  out
}

s10_factor_support <- function(loaded, plan) {
  out <- list();ix <- 0L
  for(i in seq_len(nrow(plan))) {
    row <- plan[i,,drop=FALSE]
    d <- s10_frame(loaded,row$model,row$outcome,row$comparison)
    vars <- loaded$bundle$specifications$formulas[[row$model]]$source_variables
    factor_vars <- vars[vapply(d[vars],is.factor,logical(1))]
    if (!length(factor_vars)) next
    rep_mat <- as.matrix(d[loaded$env08$stage2_p2_rep_columns()])
    school <- as.character(d$school_id)
    w <- as.numeric(d$W_FSTUWT)
    for (nm in factor_vars) {
      tab <- table(d[[nm]],useNA='no')
      for (lev in names(tab)) {
        sub <- as.character(d[[nm]])==lev
        n <- as.integer(tab[[lev]])
        rsub <- rep_mat[sub,,drop=FALSE]
        pos_n <- if(n)colSums(rsub>0) else rep(0,80L)
        sch <- if(n) school[sub] else character()
        rep_sch <- if(n) vapply(seq_len(80L),function(j)
          length(unique(sch[rsub[,j]>0])),integer(1)) else rep(0L,80L)
        sw <- if(n) rowsum(w[sub],sch,reorder=FALSE) else matrix(0,0,1)
        share <- if(n) sum(w[sub])/sum(w) else 0
        ix<-ix+1L
        out[[ix]] <- data.frame(model=row$model,outcome=row$outcome,
                                variable=nm,level=lev,unweighted_n=n,
                                weighted_share=share,
                                n_schools_with_level=length(unique(sch)),
                                minimum_positive_weight_replicate_student_n=min(pos_n),
                                minimum_positive_weight_replicate_school_n=min(rep_sch),
                                kish_effective_n_within_level=if(n)sum(w[sub])^2/sum(w[sub]^2) else 0,
                                max_school_share_within_level=if(n)max(sw)/sum(sw) else NA_real_,
                                n_below_30_REVIEW=n<30L,
                                n_schools_below_10_REVIEW=length(unique(sch))<10L,
                                weighted_share_below_half_percent_REVIEW=share<0.005,
                                replicate_student_support_below_30_REVIEW=min(pos_n)<30,
                                replicate_school_support_below_5_REVIEW=min(rep_sch)<5,
                                no_automatic_recode_or_category_merge=TRUE,
                                stringsAsFactors=FALSE)
      }
    }
  }
  if(length(out)) do.call(rbind,out) else data.frame(
    model=character(),outcome=character(),variable=character(),level=character(),
    unweighted_n=integer(),weighted_share=numeric(),n_schools_with_level=integer(),
    minimum_positive_weight_replicate_student_n=integer(),
    minimum_positive_weight_replicate_school_n=integer(),
    kish_effective_n_within_level=numeric(),
    max_school_share_within_level=numeric(),
    n_below_30_REVIEW=logical(),n_schools_below_10_REVIEW=logical(),
    weighted_share_below_half_percent_REVIEW=logical(),
    replicate_student_support_below_30_REVIEW=logical(),
    replicate_school_support_below_5_REVIEW=logical(),
    no_automatic_recode_or_category_merge=logical(),stringsAsFactors=FALSE)
}

s10_selection_diagnostics <- function(loaded,plan) {
  parent <- loaded$bundle$analysis_view
  all_ids <- as.character(parent$student_id)
  w <- parent$W_FSTUWT
  escs <- if('stdv_escs_index' %in% names(parent))
    as.numeric(parent$stdv_escs_index) else rep(NA_real_,nrow(parent))
  cutpoints <- stats::quantile(escs[is.finite(escs)],
                               probs=seq(0,1,.2),na.rm=TRUE,names=FALSE,type=7)
  # Rank-based bands avoid ambiguous duplicate numerical quantile boundaries.
  q <- rep('ESCS missing',length(escs))
  valid <- which(is.finite(escs))
  if(length(valid)) {
    ord <- rank(escs[valid],ties.method='average')
    q[valid] <- paste0('ESCS quintile ',pmin(5L,ceiling(5*ord/length(valid))))
  }
  gender <- if('st_student_gender' %in% names(parent))
    as.character(parent$st_student_gender) else rep(NA_character_,nrow(parent))
  gender[is.na(gender)] <- 'Gender missing'
  strata <- list(ALL=rep('All',nrow(parent)),gender=gender,ESCS_quintile=q)
  rows <- list();ix<-0L
  for(i in seq_len(nrow(plan))) {
    row <- plan[i,,drop=FALSE]
    d <- s10_frame(loaded,row$model,row$outcome,row$comparison)
    included <- all_ids %in% as.character(d$student_id)
    s10_assert(sum(included)==nrow(d),'Selection diagnostic student IDs differ.')
    for(kind in names(strata)) for(level in unique(strata[[kind]])) {
      sel <- strata[[kind]]==level
      nbase <- sum(sel)
      if(nbase==0L)next
      ix<-ix+1L
      rows[[ix]] <- data.frame(model=row$model,outcome=row$outcome,
                               stratifier=kind,stratum=level,n_v24=nbase,n_retained=sum(sel & included),
                               unweighted_retention=sum(sel & included)/nbase,
                               weighted_retention=sum(w[sel & included])/sum(w[sel]),
                               stringsAsFactors=FALSE)
    }
  }
  list(rows=do.call(rbind,rows),quintile_breaks=cutpoints)
}


# Audit prespecified SOURCE-value extremes as potential robustness cases, not
# missing-value codes, exclusions or automatic transformations. School totals
# are counted by distinct school IDs rather than treating repeated principal
# responses as independent school observations.
s10_source_extreme_audit <- function(data_path) {
  dat <- readRDS(data_path)
  s10_assert(is.data.frame(dat) && 'school_id' %in% names(dat),
             'Cannot inspect original source extremes without school IDs.')
  cases <- list(
    list(var='sc_num_data_projectors',rule='x > 100',
         fn=function(x) x>100,note='SC004 projector-count high values; log1p sensitivity later'),
    list(var='scdv_school_size',rule='x > 5000',
         fn=function(x) x>5000,note='SC002 exceptional reported school enrolment'),
    list(var='scdv_total_math_teachers',rule='x == 0',
         fn=function(x) x==0,note='SC182 zero mathematics teachers; verify context'),
    list(var='sc_disadvantaged_homes',rule='x >= 95',
         fn=function(x) x>=95,note='SC211 high VALID percentage (95/97 not missing codes)'),
    list(var='st_total_class_periods_per_week',rule='x == 0 OR x > 60',
         fn=function(x) x==0 | x>60,
         note='ST059 reported zero / >60 weekly periods; no automatic recode'))
  out<-lapply(cases,function(spec) {
    present<-spec$var %in% names(dat)
    x<-if(present)dat[[spec$var]] else numeric()
    numeric_ok<-present && is.numeric(x)
    flagged<-if(numeric_ok) is.finite(x) & spec$fn(x) else logical(0)
    data.frame(source_variable=spec$var,review_condition=spec$rule,
               status=if(numeric_ok)'REVIEW_SOURCE_VALUES_NOT_RECODED' else 'SOURCE_UNAVAILABLE',
               n_student_records=if(numeric_ok)sum(flagged) else NA_integer_,
               n_distinct_schools=if(numeric_ok)
                 length(unique(as.character(dat$school_id[flagged]))) else NA_integer_,
               reviewer_note=spec$note,stringsAsFactors=FALSE)
  })
  do.call(rbind,out)
}

# Complete policy approval is deliberately NOT produced by a validation PASS.
# The researcher must SAVE A COPY outside the preflight run, review the draft,
# select one tested df convention and provide a specific rationale/signature.
s10_policy_template <- function(preflight_dir,preflight_md5,register_md5='') {
  data.frame(
    approval_status='PENDING_RESEARCHER_REVIEW',
    approved_by='REPLACE_WITH_RESEARCHER_IDENTIFIER',
    approval_date='YYYY-MM-DD',
    preflight_run=preflight_dir,
    preflight_handoff_md5=preflight_md5,
    protected_working_blocks_md5=register_md5,
    measurement_governance_review='PENDING_RESEARCHER_REVIEW',
    factor_and_replicate_support_review='PENDING_RESEARCHER_REVIEW',
    measurement_sensitivity_and_HLM_plan='REPLACE_WITH_PRE_SPECIFIED_SOURCE_AND_CONTEXT_SENSITIVITY_PLAN',
    coefficient_df_primary='SELECT:design_79_OR_model_residual',
    joint_D1_df_primary='SELECT:design_79_OR_model_residual',
    primary_family='primary_48',secondary_family='secondary_9',
    primary_adjustment='BH',secondary_adjustment='BH',
    dependence_sensitivity='BY',fdr_q=0.05,
    nonestimable_policy='STOP_NO_SILENT_FAMILY_SHRINKAGE',
    sample_policy='SCRIPT08_V24_APPROVED_MASKS_ONLY',
    reviewer_rationale='REPLACE_WITH_DETAILED_PRE_ESTIMATION_METHOD_DECISION',
    stringsAsFactors=FALSE)
}
s10_read_policy <- function(path, preflight_dir, preflight_md5, register_md5) {
  s10_assert(!is.null(path) && is.character(path) && length(path)==1L &&
               !is.na(path) && file.exists(path),'Missing separately completed policy CSV.')
  p <- utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE,
                       fileEncoding='UTF-8')
  fields <- names(s10_policy_template(preflight_dir,preflight_md5,register_md5))
  s10_assert(nrow(p)==1L && setequal(names(p),fields) &&
               !anyNA(p[fields]),'Policy approval CSV must contain one complete row.')
  # v2.1.1 controlled correction: test UNCHANGED TEMPLATE PLACEHOLDERS
  # by exact field/value rather than searching for words anywhere in the row.
  # The required value REVIEWED_SELECTED_PREDICTOR_MEASUREMENT_CROSSWALK
  # legitimately contains SELECTED and must never be mistaken for SELECT:.
  placeholder_template <- s10_policy_template(
    preflight_dir,preflight_md5,register_md5)
  required_researcher_edits <- c(
    'approval_status','approved_by','approval_date',
    'measurement_governance_review','factor_and_replicate_support_review',
    'measurement_sensitivity_and_HLM_plan',
    'coefficient_df_primary','joint_D1_df_primary','reviewer_rationale')
  completed_fields <- vapply(required_researcher_edits,function(field) {
    !identical(as.character(p[[field]]),
               as.character(placeholder_template[[field]]))
  },logical(1))
  s10_assert(identical(p$approval_status,'APPROVED_FOR_SCRIPT10_ESTIMATION') &&
               all(completed_fields),
             paste('Researcher policy is not explicitly approved or still has',
                   'template placeholders:',
                   paste(names(completed_fields)[!completed_fields],collapse=', ')))
  s10_assert(nchar(trimws(p$approved_by))>=3L &&
               grepl('^\\d{4}-\\d{2}-\\d{2}$',p$approval_date) &&
               !is.na(as.Date(p$approval_date)),
             'Researcher identifier or approval date is invalid.')
  s10_assert(identical(p$preflight_run,preflight_dir) &&
               identical(p$preflight_handoff_md5,preflight_md5) &&
               identical(p$protected_working_blocks_md5,register_md5),
             'Policy is not bound to the preflight AND protected measurement register.')
  s10_assert(
    identical(p$measurement_governance_review,
              'REVIEWED_SELECTED_PREDICTOR_MEASUREMENT_CROSSWALK') &&
      identical(p$factor_and_replicate_support_review,
                'REVIEWED_FACTOR_SCHOOL_AND_REPLICATE_SUPPORT') &&
      nchar(trimws(p$measurement_sensitivity_and_HLM_plan))>=80L,
    'The measurement caveats, factor/replicate support and downstream plan need explicit researcher approval.')
  allowed_df <- c('design_79','model_residual')
  s10_assert(p$coefficient_df_primary %in% allowed_df &&
               p$joint_D1_df_primary %in% allowed_df,
             'Only Script 09 tested finite-df conventions are admissible.')
  s10_assert(identical(p$primary_family,'primary_48') &&
               identical(p$secondary_family,'secondary_9') &&
               identical(p$primary_adjustment,'BH') &&
               identical(p$secondary_adjustment,'BH') &&
               identical(p$dependence_sensitivity,'BY') &&
               identical(as.numeric(p$fdr_q),0.05) &&
               identical(p$nonestimable_policy,'STOP_NO_SILENT_FAMILY_SHRINKAGE') &&
               identical(p$sample_policy,'SCRIPT08_V24_APPROVED_MASKS_ONLY') &&
               nchar(trimws(p$reviewer_rationale))>=60L,
             'Family, FDR, missing-hypothesis policy or rationale not approved.')
  p
}

s10_df <- function(policy, kind, design, residual) {
  value <- if(kind=='coefficient') policy$coefficient_df_primary else
    policy$joint_D1_df_primary
  if(identical(value,'design_79')) design else residual
}

s10_diagnostics <- function(fit, d, model, outcome) {
  pf <- fit$preflight; X<-pf$x; w<-d$W_FSTUWT
  WX <- sweep(X,1L,sqrt(w),'*')
  qrx<-qr(WX); s10_assert(qrx$rank==ncol(X),'Weighted model matrix rank lost.')
  lev <- rowSums(qr.Q(qrx,complete=FALSE)^2)
  s10_assert(all(is.finite(lev)) && max(lev)<=1+1e-8 &&
               abs(sum(lev)-ncol(X))<1e-5,'Invalid leverage diagnostics.')
  out <- lapply(seq_len(10L),function(i) {
    v <- fit$manual[[i]]
    y <- d[[pf$pv_cols[[i]]]]
    e <- as.numeric(y-X%*%v$beta)
    mu <- stats::weighted.mean(y,w)
    sse<-sum(w*e^2); sst<-sum(w*(y-mu)^2)
    s10_assert(is.finite(sst)&&sst>0&&sse>=0,'Residual sums of squares invalid.')
    data.frame(model=model,outcome=outcome,pv=i,n=nrow(d),
               weighted_rmse_DESCRIPTIVE=sqrt(sse/sum(w)),
               weighted_r2_DESCRIPTIVE=1-sse/sst,
               weighted_residual_mean=stats::weighted.mean(e,w),
               p95_absolute_residual_UNWEIGHTED=as.numeric(stats::quantile(abs(e),.95,names=FALSE)),
               max_weighted_leverage=max(lev),
               n_leverage_gt_2p_over_n=sum(lev>2*ncol(X)/nrow(X)),
               n_leverage_gt_4p_over_n=sum(lev>4*ncol(X)/nrow(X)),
               stringsAsFactors=FALSE)
  })
  do.call(rbind,out)
}

s10_covariance_diagnostics <- function(M,label) {
  s10_assert(is.matrix(M) && nrow(M)==ncol(M) &&
               all(is.finite(M)) &&
               max(abs(M-t(M)))<1e-7*max(1,max(abs(M))),
             paste('Invalid covariance matrix:',label))
  d<-diag(M)
  s10_assert(all(d>0),'Nonpositive coefficient variance.')
  vals<-eigen(stats::cov2cor(M),symmetric=TRUE,only.values=TRUE)$values
  s10_assert(min(vals)>0,'Singular coefficient correlation matrix.')
  max(vals)/min(vals)
}

s10_coefficient_rows <- function(fit,model,domain,role,policy,df_design,df_resid,
                                 env08) {
  chosen <- s10_df(policy,'coefficient',df_design,df_resid)
  estimates <- env08$stage2_p2_coefficient_inference(fit$pooled,
                                                     df_complete=chosen)
  ref79 <- env08$stage2_p2_coefficient_inference(fit$pooled,
                                                 df_complete=df_design)
  alternative <- env08$stage2_p2_coefficient_inference(fit$pooled,
                                                       df_complete=df_resid)
  large <- env08$stage2_p2_coefficient_inference(fit$pooled,df_complete=Inf)
  m <- s10_term_map(fit$preflight)
  s10_assert(identical(as.character(estimates$term),m$coefficient),
             'Coefficient identities differ from the preapproved model matrix.')
  estimates$model<-model; estimates$outcome<-domain; estimates$analysis_role<-role
  estimates$source_predictor<-m$term
  estimates$complete_df_policy<-policy$coefficient_df_primary
  estimates$p_design79_sensitivity<-ref79$p_unadjusted
  estimates$p_residual_df_sensitivity<-alternative$p_unadjusted
  estimates$p_large_sample_sensitivity<-large$p_unadjusted
  estimates$source='PV10_FayBRR80_adjusted_association_not_causal'
  estimates
}

s10_primary_results <- function(fit, model,domain,h09,policy,env08,env09,
                                df_design,df_resid) {
  these <- h09$primary_family[h09$primary_family$model==model &
                                h09$primary_family$outcome==domain,,drop=FALSE]
  if(nrow(these)==0L) return(NULL)
  tm <- s10_term_map(fit$preflight)
  df_one <- s10_df(policy,'coefficient',df_design,df_resid)
  df_joint <- s10_df(policy,'joint',df_design,df_resid)
  ci <- env08$stage2_p2_coefficient_inference(fit$pooled,df_complete=df_one)
  ci79 <- env08$stage2_p2_coefficient_inference(fit$pooled,df_complete=df_design)
  cires <- env08$stage2_p2_coefficient_inference(fit$pooled,df_complete=df_resid)
  large <- env08$stage2_p2_coefficient_inference(fit$pooled,df_complete=Inf)
  result <- lapply(seq_len(nrow(these)),function(i) {
    z<-these[i,,drop=FALSE]
    cols<-tm$coefficient[tm$term==z$predictor]
    want<-strsplit(as.character(z$coefficient_names),' | ',fixed=TRUE)[[1L]]
    s10_assert(identical(cols,want) && length(cols)==z$numerator_df,
               paste('Primary test restriction changed:',model,domain,z$predictor))
    if(length(cols)==1L) {
      ii<-match(cols,ci$term)
      s10_assert(length(ii)==1L && !is.na(ii),'Single coefficient missing.')
      data.frame(model=model,outcome=domain,predictor=z$predictor,
                 test_type='single_coefficient_BR',numerator_df=1L,
                 coefficient_names=cols,statistic_type='t',statistic=ci$t[ii],
                 denominator_df=ci$df[ii],p_unadjusted=ci$p_unadjusted[ii],
                 p_design79_sensitivity=ci79$p_unadjusted[ii],
                 p_residual_df_sensitivity=cires$p_unadjusted[ii],
                 p_large_sample_sensitivity=large$p_unadjusted[ii],
                 joint_relative_variance_increase=NA_real_,
                 df_policy=policy$coefficient_df_primary,stringsAsFactors=FALSE)
    } else {
      s10_assert(length(cols)==8L && z$test_type=='D1_joint',
                 'Only approved 8-coefficient factors are primary joint tests.')
      jt<-env09$s09_d1_from_per_pv(fit$manual,cols,
                                   df_complete=df_joint,crosscheck=TRUE)
      jt79<-if(df_joint==df_design)jt else
        env09$s09_d1_from_per_pv(fit$manual,cols,
                                 df_complete=df_design,crosscheck=FALSE)
      jtres<-if(df_joint==df_resid)jt else
        env09$s09_d1_from_per_pv(fit$manual,cols,
                                 df_complete=df_resid,crosscheck=FALSE)
      data.frame(model=model,outcome=domain,predictor=z$predictor,
                 test_type='D1_joint',numerator_df=8L,
                 coefficient_names=paste(cols,collapse=' | '),
                 statistic_type='D1_F',statistic=jt$F,
                 denominator_df=jt$df2,p_unadjusted=jt$p,
                 p_design79_sensitivity=jt79$p,
                 p_residual_df_sensitivity=jtres$p,
                 p_large_sample_sensitivity=NA_real_,
                 joint_relative_variance_increase=jt$RIV,
                 df_policy=policy$joint_D1_df_primary,stringsAsFactors=FALSE)
    }
  })
  do.call(rbind,result)
}

s10_secondary_results <- function(fit, domain,h09,policy,env09,df_design,df_resid) {
  these<-h09$secondary_family[h09$secondary_family$outcome==domain,,drop=FALSE]
  s10_assert(nrow(these)==3L,'Secondary family lost a domain comparison.')
  joint_df<-s10_df(policy,'joint',df_design,df_resid)
  result<-lapply(seq_len(nrow(these)),function(i) {
    z<-these[i,,drop=FALSE]
    cols<-strsplit(as.character(z$full_U1_tested_coefficient_names),
                   ' | ',fixed=TRUE)[[1L]]
    s10_assert(length(cols)==z$numerator_df && !anyDuplicated(cols),
               'Locked secondary joint restriction is invalid.')
    jt<-env09$s09_d1_from_per_pv(fit$manual,cols,df_complete=joint_df,
                                 crosscheck=TRUE)
    jt79<-if(joint_df==df_design)jt else
      env09$s09_d1_from_per_pv(fit$manual,cols,df_complete=df_design,
                               crosscheck=FALSE)
    jtres<-if(joint_df==df_resid)jt else
      env09$s09_d1_from_per_pv(fit$manual,cols,df_complete=df_resid,
                               crosscheck=FALSE)
    data.frame(reduced_model=z$reduced_model,full_model=z$full_model,
               outcome=domain,numerator_df=z$numerator_df,common_n=z$common_n,
               coefficient_names=paste(cols,collapse=' | '),
               statistic_type='D1_F',statistic=jt$F,denominator_df=jt$df2,
               p_unadjusted=jt$p,p_design79_sensitivity=jt79$p,
               p_residual_df_sensitivity=jtres$p,
               joint_relative_variance_increase=jt$RIV,
               df_policy=policy$joint_D1_df_primary,stringsAsFactors=FALSE)
  })
  do.call(rbind,result)
}

s10_merge_family <- function(inventory,tests,identifiers,family,env09) {
  approved<-env09$s09_adjust_complete_family(inventory,tests,identifiers,family)
  key<-function(z)do.call(paste,c(z[identifiers],sep='||'))
  ix<-match(key(approved),key(tests))
  s10_assert(!anyNA(ix) && !anyDuplicated(ix),
             'Cannot match every substantive hypothesis to locked inventory.')
  for(nm in setdiff(names(tests),c(identifiers,'p_unadjusted'))) {
    v<-tests[[nm]][ix]
    if(nm %in% names(approved))
      s10_assert(identical(as.character(approved[[nm]]),as.character(v)),
                 paste('Estimated test conflicts with approved inventory:',nm))
    else approved[[nm]]<-v
  }
  s10_assert(all(is.finite(approved$p_BH)) && all(is.finite(approved$p_BY)),
             'Missing family-adjusted p-values.')
  approved
}

run_stage2_script10 <- function(
    mode=c('preflight','estimate'),
    script08_run=paste0('output/private/inferential_modeling/2022/',
                        'design_based_regression_engine_validation/run_20261118_211531_pid23000'),
    script09_run=paste0('output/private/inferential_modeling/2022/',
                        'inferential_testing_reporting_validation/run_20261119_080107_pid23000'),
    preflight_run=NULL,policy_csv=NULL,authorisation=NULL,
    script10_path=s10_source_path(
      '10_primary_design_based_regression_and_diagnostics.R'),
    output_root='output/private/inferential_modeling/2022/primary_design_based_regression') {
  mode<-match.arg(mode)
  token<-'I_AUTHORISE_SCRIPT10_V24_DESIGN_BASED_ESTIMATION'
  if(mode=='estimate') {
    s10_assert(identical(authorisation,token),
               'Estimation requires the EXACT explicit researcher authorisation token.')
    s10_assert(is.character(preflight_run) && length(preflight_run)==1L &&
                 !is.na(preflight_run) && dir.exists(preflight_run),
               'Estimation requires a separately reviewed Script 10 preflight run.')
    s10_assert(is.character(policy_csv) && length(policy_csv)==1L &&
                 !is.na(policy_csv) && file.exists(policy_csv),
               'Estimation requires a separate signed researcher policy CSV.')
  } else {
    s10_assert(is.null(preflight_run) && is.null(policy_csv) &&
                 is.null(authorisation),
               'Preflight must not receive substantive authorisation parameters.')
  }
  started<-Sys.time()
  run_id<-paste0('run_',format(started,'%Y%m%d_%H%M%S'),
                 '_pid',Sys.getpid())
  outdir<-file.path(output_root,run_id)
  s10_assert(!dir.exists(outdir),'Refusing to overwrite an existing run.')
  dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  s10_assert(dir.exists(outdir),'Cannot create unique private output directory.')
  paths<-s10_inputs(script08_run,script09_run,script10_path)
  if(mode=='estimate') paths<-c(paths,Researcher_policy_csv=policy_csv,
                                Script10_preflight_handoff=file.path(preflight_run,
                                                                     '11_SCRIPT10_PREFLIGHT_HANDOFF_NOT_AUTHORISATION.rds'))
  checks<-list();warnings_seen<-character();error_message<-''
  hashes_before<-NULL;resolved_before<-NULL;manifest<-NULL
  loaded<-NULL;preflight<-NULL;restrictions<-NULL;factor_support<-NULL
  selection<-NULL;source_extremes<-NULL;policy<-NULL;model_progress<-NULL;pooled<-list()
  measurement_governance<-NULL;downstream_measurement<-NULL
  result_models<-NULL;coefficients<-NULL;primary_final<-NULL
  secondary_final<-NULL;crosschecks<-NULL;pv_diag<-NULL
  record<-function(name,ok,note='') {
    checks[[length(checks)+1L]]<<-data.frame(
      check=name,status=if(isTRUE(ok))'PASS' else 'FAIL',
      note=as.character(note),stringsAsFactors=FALSE)
    if(!isTRUE(ok)) stop(paste('SCRIPT10 CHECK FAILED:',name,note),call.=FALSE)
    invisible(TRUE)
  }
  out_csv<-function(data,name) {
    file<-file.path(outdir,name)
    s10_assert(!file.exists(file),paste('Output already exists:',name))
    utils::write.csv(data,file,row.names=FALSE,na='',fileEncoding='UTF-8')
    invisible(file)
  }
  out_rds<-function(data,name) {
    file<-file.path(outdir,name)
    s10_assert(!file.exists(file),paste('Output already exists:',name))
    saveRDS(data,file,version=3)
    invisible(file)
  }
  passed<-tryCatch(withCallingHandlers({
    record('required_R_packages',all(vapply(c('survey','mitools','mitml'),
                                            requireNamespace,logical(1),quietly=TRUE)),
           'survey, mitools, mitml must be installed manually.')
    record('protected_sources_exist',all(file.exists(paths)),
           paste(names(paths)[!file.exists(paths)],collapse=', '))
    finfo<-file.info(paths)
    record('protected_sources_nonempty',all(is.finite(finfo$size) & finfo$size>0) &&
             finfo$size[match('Script10_source',names(paths))]>10000,
           'Save the full Script 10 file before sourcing or running.')
    record('Script10_saved_source_parses',length(parse(paths[['Script10_source']]))>0,
           'The on-disk source must parse successfully.')
    hashes_before<-vapply(paths,s10_md5,character(1))
    resolved_before<-vapply(paths,normalizePath,character(1),
                            winslash='/',mustWork=TRUE)
    check08<-utils::read.csv(paths[['Script08_checks']],stringsAsFactors=FALSE)
    check09<-utils::read.csv(paths[['Script09_checks']],stringsAsFactors=FALSE)
    record('Script08_83_PASS',nrow(check08)==83L &&
             all(check08$status=='PASS'),'Use accepted Script 08 v1.2 run only.')
    record('Script09_81_PASS',nrow(check09)==81L &&
             all(check09$status=='PASS'),'Use accepted Script 09 v1.2 run only.')
    m08<-utils::read.csv(paths[['Script08_manifest']],stringsAsFactors=FALSE)
    m09<-utils::read.csv(paths[['Script09_manifest']],stringsAsFactors=FALSE)
    record('historical_source_manifests_passed',nrow(m08)==12L &&
             nrow(m09)==13L && all(m08$unchanged) && all(m09$unchanged),
           'Original accepted source records must remain unchanged.')
    # The full Script 09 loader revalidates *every* protected source, including
    # the historical 12-source Script 08 manifest and rebuilt v2.4 masks.
    loaded<-s10_load_upstream(paths)
    record('source_locked_v24_and_Script09_handoffs',
           length(loaded$bundle$specifications$model_masks)==53L &&
             length(loaded$bundle$specifications$common_sample_masks)==46L &&
             nrow(loaded$h09$primary_family)==48L &&
             nrow(loaded$h09$secondary_family)==9L,
           'Independent full-source readback; historical v2.1 masks never transplanted.')
    record('three_domain_plan_prespecified',
           nrow(s10_plan())==12L && nrow(s10_plan()[
             s10_plan()$model=='U1_complete_in_out_union',])==3L,
           'Nine I1/O1/C1 models; three U1 common-sample fits.')
    plan<-s10_plan()
    model_masks<-loaded$bundle$specifications$model_masks
    common_masks<-loaded$bundle$specifications$common_sample_masks
    cross_domain_masks_ok<-all(vapply(unique(plan$model),function(m) {
      ks<-paste(m,c('MATH','READ','SCIE'),sep='__')
      length(model_masks[ks])==3L &&
        all(vapply(model_masks[ks],function(z)
          identical(z,model_masks[[ks[1L]]]),logical(1)))
    },logical(1)))
    cks<-paste('full_I1_O1_union_nested_block',c('MATH','READ','SCIE'),sep='__')
    record('planned_cross_domain_masks_identical',
           cross_domain_masks_ok &&
             all(vapply(common_masks[cks],function(z)
               identical(z,common_masks[[cks[1L]]]),logical(1))),
           'Approved students identical across MATH, READ and SCIE for each plan.')
    restrictions<-s10_check_inventory(loaded,plan)
    record('exact_48_plus_9_hypotheses_and_U1_nested_columns',
           nrow(restrictions)==57L,
           'All coefficient names, categorical terms, nested columns verified.')
    pp<-lapply(seq_len(nrow(plan)),function(i) s10_preflight_one(loaded,plan[i,,drop=FALSE]))
    preflight<-do.call(rbind,pp)
    record('twelve_model_design_and_replicate_rank_preflights',
           nrow(preflight)==12L &&
             all(preflight$min_replicate_rank==preflight$coefficient_columns) &&
             all(preflight$weighted_mass_share_of_v24>0) &&
             all(preflight$survey_design_df==79),
           'All 80 replicate model matrices full rank for each of 12 specifications.')
    measurement_governance<-s10_measurement_governance_crosswalk(
      loaded,paths,plan)
    downstream_measurement<-s10_downstream_measurement_handoff(
      measurement_governance)
    record('274_register_reconciled_with_selected_model_membership',
           isTRUE(measurement_governance$all_selected_present) &&
             nrow(downstream_measurement)==nrow(measurement_governance$crosswalk) &&
             identical(measurement_governance$register_checksum,
                       unname(hashes_before[['Working_blocks_register']])) &&
             all(downstream_measurement$authorised_to_change_model==FALSE),
           'Selected source classes, availability and researcher holds checked; register cannot select predictors.')
    factor_support<-s10_factor_support(loaded,plan)
    record('factor_level_school_and_replicate_support_aggregates',
           is.data.frame(factor_support) &&
             all(factor_support$minimum_positive_weight_replicate_student_n>=0) &&
             all(factor_support$minimum_positive_weight_replicate_school_n>=0),
           'Low-support cells are flagged, not merged or deleted automatically.')
    selection<-s10_selection_diagnostics(loaded,plan)
    source_extremes<-s10_source_extreme_audit(loaded$h08$canonical_data_rds)
    record('factor_sample_selection_and_source_extreme_review_generated',
           is.data.frame(factor_support) && nrow(selection$rows)>0L &&
             all(is.finite(selection$rows$weighted_retention)) &&
             nrow(source_extremes)==5L &&
             all(source_extremes$status=='REVIEW_SOURCE_VALUES_NOT_RECODED'),
           'Historical five source-extreme cases logged but not recoded or excluded.')
    model_progress<-data.frame(model=plan$model,outcome=plan$outcome,
                               n_students=preflight$n_students,status='NOT_ESTIMATED',
                               stringsAsFactors=FALSE)
    if(mode=='estimate') {
      prior<-readRDS(paths[['Script10_preflight_handoff']])
      record('prior_preflight_was_validated_and_is_byte_identical',
             identical(prior$version,'script10_v2_1_1') &&
               identical(prior$status,'PASS_SCRIPT10_PREFLIGHT_ONLY_NO_ESTIMATES') &&
               identical(prior$substantive_models_estimated,FALSE) &&
               identical(prior$script08_run,script08_run) &&
               identical(prior$script09_run,script09_run) &&
               identical(prior$run_dir,preflight_run) &&
               identical(prior$source_MD5,
                         as.list(hashes_before[names(prior$source_MD5)])) &&
               identical(prior$preflight_rows,12L) &&
               identical(prior$hypothesis_count,57L),
             'Preflight and source code must be unchanged; rerun after any change.')
      s10_assert(file.exists(prior$preflight_csv) &&
                   identical(s10_md5(prior$preflight_csv),prior$preflight_csv_md5) &&
                   file.exists(prior$restriction_csv) &&
                   identical(s10_md5(prior$restriction_csv),prior$restriction_csv_md5) &&
                   file.exists(prior$governance_csv) &&
                   identical(s10_md5(prior$governance_csv),prior$governance_csv_md5) &&
                   file.exists(prior$review_flags_csv) &&
                   identical(s10_md5(prior$review_flags_csv),prior$review_flags_csv_md5) &&
                   file.exists(prior$factor_support_csv) &&
                   identical(s10_md5(prior$factor_support_csv),prior$factor_support_csv_md5) &&
                   file.exists(prior$downstream_measurement_csv) &&
                   identical(s10_md5(prior$downstream_measurement_csv),
                             prior$downstream_measurement_csv_md5),
                 'Preflight review, measurement and factor-support tables changed after acceptance.')
      s10_assert(
        identical(s10_sha_object(measurement_governance$crosswalk),
                  prior$governance_object_hash) &&
          identical(s10_sha_object(factor_support),
                    prior$factor_support_object_hash) &&
          identical(s10_sha_object(downstream_measurement),
                    prior$downstream_measurement_object_hash),
        'Current measurement crosswalk/support differs from reviewed preflight.')
      record('current_preflight_reproduces_prior_rows',
             isTRUE(all.equal(preflight,
                              utils::read.csv(prior$preflight_csv,stringsAsFactors=FALSE),
                              check.attributes=FALSE,tolerance=1e-9)),
             'Current data model diagnostics must agree with reviewed preflight.')
      policy<-s10_read_policy(policy_csv,preflight_run,
                              s10_md5(paths[['Script10_preflight_handoff']]),
                              unname(hashes_before[['Working_blocks_register']]))
      record('signed_researcher_policy_finalised_before_estimation',TRUE,
             paste('Approved df:',policy$coefficient_df_primary,
                   policy$joint_D1_df_primary,'; BH 48 and 9; BY sensitivity.'))
      # The validation-only Script 08/09 handoffs stay unchanged. The explicit
      # authorisation here is isolated to the exact 12 approved fits.
      part_coeff<-list();part_primary<-list();part_secondary<-list()
      part_model<-list();part_cross<-list();part_diagnostics<-list()
      extractor<-function(bundle,model,outcome,comparison=NULL) {
        loaded$extract(bundle,model,outcome,comparison=comparison)
      }
      for(i in seq_len(nrow(plan))) {
        r<-plan[i,,drop=FALSE]
        model<-r$model;dom<-r$outcome
        cmp<-if(nzchar(r$comparison))r$comparison else NULL
        fit<-loaded$env08$stage2_p2_fit_approved_model(
          bundle=loaded$bundle,extract_model_frame=extractor,
          model=model,domain=dom,comparison=cmp,
          substantive_authorised=TRUE,independently_crosscheck=TRUE,
          validation_handoff=loaded$h08)
        s10_assert(identical(fit$purpose,'substantive') &&
                     length(fit$manual)==10L && length(fit$survey)==10L &&
                     nrow(fit$comparisons)==10L &&
                     all(fit$comparisons$beta_match) &&
                     all(fit$comparisons$full_covariance_match),
                   paste('Independent Fay-BRR full covariance mismatch:',model,dom))
        mi<-loaded$env08$stage2_p2_mitools_crosscheck(fit)
        s10_assert(isTRUE(mi$estimate_match) && isTRUE(mi$full_T_match),
                   paste('Independent mitools pooling mismatch:',model,dom))
        dd<-preflight$survey_design_df[i]
        dr<-preflight$model_residual_df[i]
        part_coeff[[i]]<-s10_coefficient_rows(fit,model,dom,r$analysis_role,
                                              policy,dd,dr,loaded$env08)
        part_diagnostics[[i]]<-s10_diagnostics(fit,
                                               s10_frame(loaded,model,dom,r$comparison),model,dom)
        extra<-preflight[i,,drop=FALSE]
        extra$max_manual_survey_beta_diff<-max(fit$comparisons$max_beta_abs_diff)
        extra$max_manual_survey_covariance_diff<-max(fit$comparisons$max_covariance_abs_diff)
        extra$max_mitools_pooled_covariance_diff<-mi$max_T_abs_diff
        extra$max_per_PV_covariance_correlation_condition <- max(
          vapply(fit$manual,function(z)
            s10_covariance_diagnostics(z$U,'within_PV'),numeric(1)))
        extra$Ubar_correlation_condition<-s10_covariance_diagnostics(
          fit$pooled$Ubar,'Ubar')
        extra$total_T_correlation_condition<-s10_covariance_diagnostics(
          fit$pooled$T,'Total T')
        extra$covariance_condition_above_1e8_REVIEW <- any(c(
          extra$max_per_PV_covariance_correlation_condition,
          extra$Ubar_correlation_condition,extra$total_T_correlation_condition)>1e8)
        extra$mean_PV_weighted_r2_DESCRIPTIVE<-mean(
          part_diagnostics[[i]]$weighted_r2_DESCRIPTIVE)
        extra$mean_PV_weighted_rmse_DESCRIPTIVE<-mean(
          part_diagnostics[[i]]$weighted_rmse_DESCRIPTIVE)
        extra$max_weighted_leverage<-max(
          part_diagnostics[[i]]$max_weighted_leverage)
        part_model[[i]]<-extra
        cc<-fit$comparisons;cc$model<-model;part_cross[[i]]<-cc
        if(model!='U1_complete_in_out_union')
          part_primary[[length(part_primary)+1L]]<-
          s10_primary_results(fit,model,dom,loaded$h09,policy,
                              loaded$env08,loaded$env09,dd,dr)
        else
          part_secondary[[length(part_secondary)+1L]]<-
          s10_secondary_results(fit,dom,loaded$h09,policy,
                                loaded$env09,dd,dr)
        pooled[[paste(model,dom,sep='__')]]<-list(
          model=model,outcome=dom,analysis_role=r$analysis_role,
          n_students=nrow(fit$preflight$x),n_schools=fit$preflight$schools,
          df_design=dd,df_residual=dr,
          per_pv=lapply(fit$manual,function(x)
            list(beta=x$beta,U=x$U,pv=x$pv)),
          pooled=fit$pooled,
          source_data_rows_exported=FALSE,
          publication_ready=FALSE)
        model_progress$status[i]<-'FIT_PV10_BRR80_SURVEY_MITOOLS_CROSSCHECKED'
        cat(sprintf('Script 10 model cross-check: %s / %s (%d of 12)\n',
                    model,dom,i))
        rm(fit)
      }
      coefficients<-do.call(rbind,part_coeff)
      primary_raw<-do.call(rbind,part_primary)
      secondary_raw<-do.call(rbind,part_secondary)
      result_models<-do.call(rbind,part_model)
      crosschecks<-do.call(rbind,part_cross)
      pv_diag<-do.call(rbind,part_diagnostics)
      primary_final<-s10_merge_family(loaded$h09$primary_family,primary_raw,
                                      c('model','outcome','predictor'),'primary_48',loaded$env09)
      secondary_final<-s10_merge_family(loaded$h09$secondary_family,secondary_raw,
                                        c('reduced_model','full_model','outcome'),'secondary_9',loaded$env09)
      record('twelve_full_10PV_BRR_crosschecked_fits',nrow(result_models)==12L &&
               nrow(crosschecks)==120L && all(crosschecks$beta_match) &&
               all(crosschecks$full_covariance_match),
             'Each model independently checked across all ten PVs and 80 replicates.')
      record('complete_adjusted_48_and_9_family_results',
             nrow(primary_final)==48L && nrow(secondary_final)==9L &&
               all(is.finite(primary_final$p_BH)) &&
               all(is.finite(secondary_final$p_BH)) &&
               all(primary_final$p_BY>=primary_final$p_BH-1e-10) &&
               all(secondary_final$p_BY>=secondary_final$p_BH-1e-10),
             'Whole-factor D1 and locked U1 blocks included without omission.')
      record('complete_PV_diagnostics_and_aggregate_only_objects',
             nrow(pv_diag)==120L && length(pooled)==12L &&
               all(vapply(pooled,function(x)
                 identical(x$source_data_rows_exported,FALSE) &&
                   length(x$per_pv)==10L,logical(1))),
             'No student-level rows, residual vectors or identifying records exported.')
    }
    TRUE
  },warning=function(w) {
    warnings_seen<<-c(warnings_seen,conditionMessage(w))
    invokeRestart('muffleWarning')
  }),error=function(e) {error_message<<-conditionMessage(e);FALSE})
  # Generate a source manifest even on failure, if the pre-run hashes exist.
  if(!is.null(hashes_before)) {
    existence<-file.exists(paths)
    resolved_after<-vapply(paths,function(x)if(file.exists(x))
      normalizePath(x,winslash='/',mustWork=TRUE) else NA_character_,character(1))
    hashes_after<-vapply(paths,function(x)if(file.exists(x))s10_md5(x) else
      NA_character_,character(1))
    manifest<-data.frame(role=names(paths),path=unname(paths),
                         resolved_before=unname(resolved_before),resolved_after=unname(resolved_after),
                         md5_before=unname(hashes_before),md5_after=unname(hashes_after),
                         unchanged=unname(existence & !is.na(resolved_after) &
                                            resolved_before==resolved_after & hashes_before==hashes_after),
                         stringsAsFactors=FALSE)
    if(!all(manifest$unchanged)) {
      checks[[length(checks)+1L]]<-data.frame(
        check='all_input_sources_unchanged',status='FAIL',
        note=paste(manifest$role[!manifest$unchanged],collapse=', '))
      passed<-FALSE
    } else {
      checks[[length(checks)+1L]]<-data.frame(
        check='all_input_sources_unchanged',status='PASS',
        note=paste(nrow(manifest),'paths and hashes preserved'))
    }
  }
  if(length(warnings_seen)) {
    checks[[length(checks)+1L]]<-data.frame(check='unreviewed_warnings',
                                            status='FAIL',note=paste(unique(warnings_seen),collapse=' | '))
    passed<-FALSE
  }
  check_table<-if(length(checks))do.call(rbind,checks) else data.frame(
    check=character(),status=character(),note=character())
  if(!isTRUE(passed) && !any(check_table$status=='FAIL')) {
    check_table<-rbind(check_table,data.frame(
      check='UNCAUGHT_EXCEPTION',status='FAIL',note=error_message))
  }
  # Final check ledger is written AFTER handoff readback, so a failed readback
  # cannot leave an apparently all-PASS validation ledger.
  if(!is.null(manifest))out_csv(manifest,'02_PROTECTED_SOURCE_MANIFEST.csv')
  if(!is.null(preflight))out_csv(preflight,'03_TWELVE_MODEL_PREFLIGHT_NOT_ESTIMATES.csv')
  if(!is.null(restrictions))out_csv(restrictions,'04_ALL_57_LOCKED_RESTRICTIONS.csv')
  if(!is.null(factor_support))out_csv(factor_support,'05_FACTOR_LEVEL_SUPPORT_REVIEW.csv')
  if(!is.null(selection))out_csv(selection$rows,'06_SAMPLE_RETENTION_BY_GROUP_REVIEW.csv')
  if(!is.null(model_progress))out_csv(model_progress,'07_MODEL_EXECUTION_STATUS.csv')
  if(!is.null(source_extremes))out_csv(source_extremes,'23_SOURCE_EXTREMES_FOR_LATER_SENSITIVITY.csv')
  if(!is.null(measurement_governance)) {
    out_csv(measurement_governance$crosswalk,
            '24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv')
    out_csv(measurement_governance$review,
            '25_SELECTED_PREDICTOR_MEASUREMENT_REVIEW_FLAGS.csv')
  }
  if(!is.null(downstream_measurement))
    out_csv(downstream_measurement,
            '26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv')
  if(length(warnings_seen))writeLines(unique(warnings_seen),
                                      file.path(outdir,'12_UNREVIEWED_WARNINGS.txt'))
  good<-isTRUE(passed) && nrow(check_table)>0L &&
    all(check_table$status=='PASS') && !is.null(manifest) &&
    all(manifest$unchanged) && !is.null(preflight) && nrow(preflight)==12L &&
    !is.null(restrictions) && nrow(restrictions)==57L &&
    length(warnings_seen)==0L
  status<-if(!good)'FAIL_DO_NOT_USE_FOR_SUBSTANTIVE_INFERENCE' else if(mode=='preflight')
    'PASS_SCRIPT10_PREFLIGHT_ONLY_NO_ESTIMATES' else
      'PASS_SCRIPT10_ESTIMATION_CROSSCHECKED_RESEARCHER_REVIEW_PENDING'
  # Only fully successful estimation runs may export aggregate model outputs.
  if(good && mode=='estimate') {
    out_csv(primary_final,'08_PRIMARY_48_BH_BY_ACTUAL_TESTS_REVIEW_GATED.csv')
    out_csv(secondary_final,'09_SECONDARY_9_U1_BLOCK_TESTS_REVIEW_GATED.csv')
    out_csv(coefficients,'10_PV_POOLED_COEFFICIENTS_CI_REVIEW_GATED.csv')
    out_csv(result_models,'13_MODEL_DIAGNOSTICS_REVIEW_GATED.csv')
    out_csv(crosschecks,'14_ALL_120_PV_COVARIANCE_CROSSCHECKS.csv')
    out_csv(pv_diag,'15_ALL_120_PV_DESCRIPTIVE_FIT_DIAGNOSTICS.csv')
    out_rds(pooled,'16_POOLED_BETA_AND_COVARIANCE_NO_STUDENT_ROWS.rds')
    out_csv(policy,'17_SIGNED_REPORTING_POLICY_USED_READ_ONLY_COPY.csv')
  }
  # Accept preflight only after the final status and all source checks pass.
  if(good && mode=='preflight') {
    handoff_file<-file.path(outdir,'11_SCRIPT10_PREFLIGHT_HANDOFF_NOT_AUTHORISATION.rds')
    handoff_ok<-tryCatch({
      handoff<-list(version='script10_v2_1_1',mode=mode,status=status,
                    run_dir=outdir,script08_run=script08_run,script09_run=script09_run,
                    source_MD5=as.list(hashes_before),
                    source_resolved_paths=as.list(resolved_before),
                    preflight_csv=file.path(outdir,'03_TWELVE_MODEL_PREFLIGHT_NOT_ESTIMATES.csv'),
                    preflight_csv_md5=s10_md5(file.path(outdir,
                                                        '03_TWELVE_MODEL_PREFLIGHT_NOT_ESTIMATES.csv')),
                    restriction_csv=file.path(outdir,'04_ALL_57_LOCKED_RESTRICTIONS.csv'),
                    restriction_csv_md5=s10_md5(file.path(outdir,
                                                          '04_ALL_57_LOCKED_RESTRICTIONS.csv')),
                    governance_csv=file.path(outdir,
                                             '24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv'),
                    governance_csv_md5=s10_md5(file.path(outdir,
                                                         '24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv')),
                    review_flags_csv=file.path(outdir,
                                               '25_SELECTED_PREDICTOR_MEASUREMENT_REVIEW_FLAGS.csv'),
                    review_flags_csv_md5=s10_md5(file.path(outdir,
                                                           '25_SELECTED_PREDICTOR_MEASUREMENT_REVIEW_FLAGS.csv')),
                    factor_support_csv=file.path(outdir,'05_FACTOR_LEVEL_SUPPORT_REVIEW.csv'),
                    factor_support_csv_md5=s10_md5(file.path(outdir,
                                                             '05_FACTOR_LEVEL_SUPPORT_REVIEW.csv')),
                    downstream_measurement_csv=file.path(outdir,
                                                         '26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv'),
                    downstream_measurement_csv_md5=s10_md5(file.path(outdir,
                                                                     '26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv')),
                    governance_object_hash=s10_sha_object(measurement_governance$crosswalk),
                    factor_support_object_hash=s10_sha_object(factor_support),
                    downstream_measurement_object_hash=s10_sha_object(downstream_measurement),
                    protected_working_blocks_md5=unname(hashes_before[['Working_blocks_register']]),
                    n_selected_model_variable_memberships=nrow(measurement_governance$crosswalk),
                    n_measurement_governance_review_flags=nrow(measurement_governance$review),
                    preflight_rows=12L,hypothesis_count=57L,
                    substantive_models_estimated=FALSE,publication_ready=FALSE,
                    df_and_hypothesis_policy_approved=FALSE,
                    pending_review=c('Complete approval CSV before fitting',
                                     'Selected-predictor measurement governance and candidate-vs-model approvals',
                                     'Sparse factor cells and replicate-specific school/level support',
                                     'Weighted school concentration',
                                     'Selection by ESCS/gender and model sample',
                                     'School vs home-context measurement limitations',
                                     'Source extremes, functional forms, moderation and HLM sensitivity planning'),
                    warning='Validation of eligibility and weighted matrix structure only.')
      hpath<-out_rds(handoff,'11_SCRIPT10_PREFLIGHT_HANDOFF_NOT_AUTHORISATION.rds')
      verify<-readRDS(hpath)
      s10_assert(identical(verify$version,'script10_v2_1_1') &&
                   identical(verify$substantive_models_estimated,FALSE) &&
                   identical(verify$source_MD5,as.list(hashes_before)) &&
                   identical(verify$preflight_csv_md5,s10_md5(verify$preflight_csv)) &&
                   identical(verify$restriction_csv_md5,s10_md5(verify$restriction_csv)) &&
                   identical(verify$governance_csv_md5,s10_md5(verify$governance_csv)) &&
                   identical(verify$review_flags_csv_md5,s10_md5(verify$review_flags_csv)) &&
                   identical(verify$factor_support_csv_md5,s10_md5(verify$factor_support_csv)) &&
                   identical(verify$downstream_measurement_csv_md5,
                             s10_md5(verify$downstream_measurement_csv)) &&
                   identical(verify$protected_working_blocks_md5,
                             unname(hashes_before[['Working_blocks_register']])),
                 'Preflight handoff readback or measurement-governance provenance failed.')
      out_csv(s10_policy_template(outdir,s10_md5(hpath),
                                  unname(hashes_before[['Working_blocks_register']])),
              '18_RESEARCHER_REPORTING_POLICY_TEMPLATE_EDIT_A_COPY.csv')
      TRUE
    },error=function(e){
      error_message <<- conditionMessage(e)
      if(file.exists(handoff_file)) unlink(handoff_file)
      FALSE
    })
    check_table<-rbind(check_table,data.frame(
      check='preflight_handoff_final_readback',
      status=if(handoff_ok)'PASS' else 'FAIL',
      note=if(handoff_ok)'Source-bound preflight readback passed' else error_message))
    if(!handoff_ok) {good<-FALSE;status<-'FAIL_DO_NOT_USE_FOR_SUBSTANTIVE_INFERENCE'}
  }
  if(good && mode=='estimate') {
    handoff_file<-file.path(outdir,'19_SCRIPT10_ESTIMATION_HANDOFF_REVIEW_GATED.rds')
    handoff_ok<-tryCatch({
      handoff<-list(version='script10_v2_1_1',mode=mode,status=status,
                    run_dir=outdir,script08_run=script08_run,script09_run=script09_run,
                    source_MD5=as.list(hashes_before),
                    policy_approval=as.list(policy),policy_md5=s10_md5(policy_csv),
                    preflight_run=preflight_run,
                    protected_working_blocks_md5=unname(hashes_before[['Working_blocks_register']]),
                    measurement_governance_csv=file.path(outdir,
                                                         '24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv'),
                    measurement_governance_csv_md5=s10_md5(file.path(outdir,
                                                                     '24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv')),
                    downstream_measurement_csv=file.path(outdir,
                                                         '26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv'),
                    downstream_measurement_csv_md5=s10_md5(file.path(outdir,
                                                                     '26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv')),
                    substantive_models_estimated=TRUE,full_covariance_crosschecked=TRUE,
                    all_10_PVs=TRUE,all_80_FayBRR=TRUE,
                    primary_hypotheses=48L,secondary_hypotheses=9L,
                    aggregate_pooled_objects=file.path(outdir,
                                                       '16_POOLED_BETA_AND_COVARIANCE_NO_STUDENT_ROWS.rds'),
                    publication_ready=FALSE,
                    moderation_HLM_and_sensitivity_authorised=FALSE,
                    researcher_review_required=TRUE,
                    warning='Observational adjusted associations; no causal interpretation.')
      hpath<-out_rds(handoff,'19_SCRIPT10_ESTIMATION_HANDOFF_REVIEW_GATED.rds')
      verify<-readRDS(hpath)
      s10_assert(identical(verify$status,status) &&
                   identical(verify$source_MD5,as.list(hashes_before)) &&
                   identical(verify$policy_md5,s10_md5(policy_csv)) &&
                   identical(verify$publication_ready,FALSE) &&
                   identical(verify$moderation_HLM_and_sensitivity_authorised,FALSE) &&
                   file.exists(verify$aggregate_pooled_objects) &&
                   identical(verify$protected_working_blocks_md5,
                             unname(hashes_before[['Working_blocks_register']])) &&
                   identical(verify$measurement_governance_csv_md5,
                             s10_md5(verify$measurement_governance_csv)) &&
                   identical(verify$downstream_measurement_csv_md5,
                             s10_md5(verify$downstream_measurement_csv)),
                 'Estimation handoff readback or source lock failed.')
      TRUE
    },error=function(e){
      error_message <<- conditionMessage(e)
      if(file.exists(handoff_file)) unlink(handoff_file)
      FALSE
    })
    check_table<-rbind(check_table,data.frame(
      check='estimation_handoff_final_readback',
      status=if(handoff_ok)'PASS' else 'FAIL',
      note=if(handoff_ok)'Review-gated estimation readback passed' else error_message))
    if(!handoff_ok) {good<-FALSE;status<-'FAIL_DO_NOT_USE_FOR_SUBSTANTIVE_INFERENCE'}
  }
  out_csv(check_table,'01_SCRIPT10_IMPLEMENTATION_CHECKS.csv')
  summary<-c('PISA 2022 THAILAND — SCRIPT 10 v2.1.1',
             paste('MODE:',mode),paste('STATUS:',status),paste('OUTPUT:',outdir),
             paste('PASS:',sum(check_table$status=='PASS'),
                   'FAIL:',sum(check_table$status=='FAIL')),
             paste('Current v2.4 model preflights:',if(is.null(preflight))0 else
               nrow(preflight),'of 12'),
             paste('Locked hypothesis restrictions:',if(is.null(restrictions))0 else
               nrow(restrictions),'of 57'),
             paste('Models estimated:',if(is.null(model_progress))0 else
               sum(grepl('^FIT_',model_progress$status)),'of 12'),
             'PISA design: ten plausible values per domain; 80 Fay-BRR replicates; rho=0.5.',
             'Study inference: adjusted associations, not causal effects.',
             'Primary 48 and secondary 9 hypothesis families remain distinct.',
             'The 274-register is protected and directly crosswalked; it does not select models.',
             'Measurement and sparse-factor caveats require separate researcher review.',
             'Reporting/df policy must be explicitly approved before substantive fitting.',
             'No automated HLM, moderation, exploratory model selection or sensitivity refits.',
             'All model-estimate outputs are review gated, not publication approved.',
             paste('Warnings:',length(warnings_seen)),
             paste('Elapsed_seconds:',round(as.numeric(difftime(Sys.time(),started,
                                                                units='secs')),1)),
             if(nzchar(error_message))paste('ERROR:',error_message) else 'ERROR: none')
  writeLines(summary,file.path(outdir,'20_RUN_SUMMARY_AND_LIMITS.txt'))
  writeLines(capture.output(utils::sessionInfo()),
             file.path(outdir,'21_R_SESSION_INFO.txt'))
  checklist<-c('SCRIPT 10 — REQUIRED RESEARCHER REVIEW',
               paste('Run:',outdir),paste('Status:',status),
               'Preflight: review all 12 sample/design/matrix/replicate-rank audits.',
               'Preflight: inspect sparse factors and ESCS/gender differential retention.',
               'Preflight: review direct 274-register crosswalk, source/level/type checks and all priority flags.',
               'Preflight: distinguish candidate screening approval from G01–G16 model membership.',
               'Preflight: inspect per-level weighted, school and all-replicate support diagnostics.',
               'Preflight: review weighted school concentration and measurement-source extremes.',
               'Preflight: document measurement cautions and context/functional-form/HLM sensitivity plan.',
               'Preflight: select df policy and ratify the fixed 48/9 families BEFORE estimation.',
               'Estimation: inspect all 120 survey covariance and 120 residual diagnostics.',
               'Estimation: examine coefficient uncertainty, leverage, conditioning and flags.',
               'Estimation: compare preapproved BH and BY outputs, and df sensitivities.',
               'Estimation: assess primary, secondary and common-sample comparability.',
               'Later: moderation, HLM level-specific weighting and sensitivity refits need',
               'separate explicit protocols and approvals. No causal claims are authorised.')
  writeLines(checklist,file.path(outdir,'22_RESEARCHER_REVIEW_CHECKLIST.txt'))
  cat(paste(summary,collapse='\n'),'\n')
  if(!good)stop('Script 10 did not pass; inspect output folder: ',outdir,
                call.=FALSE)
  invisible(list(mode=mode,status=status,output_dir=outdir,
                 checks=check_table,preflight=preflight))
}

# Source starts only a NON-ESTIMATING preflight. Set FALSE to source definitions.
if (!exists('RUN_SCRIPT10_AUTOMATICALLY',inherits=FALSE) ||
    isTRUE(RUN_SCRIPT10_AUTOMATICALLY)) {
  script10_results<-run_stage2_script10(mode='preflight')
}
