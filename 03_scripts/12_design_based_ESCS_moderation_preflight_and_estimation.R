# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 12 v2.2.4 (20 November 2026)
# G14 THEORY-LED DESIGN-BASED STUDENT-LEVEL ESCS MODERATION
# APPROVED G14A H6/H7 ADDENDUM: PREFLIGHT + SEPARATELY GATED ESTIMATION
# =============================================================================
# v2.2.1 HOTFIX: case-normalised literal matching for protected original G14
# scope check; retains the same 18-test plan, data/weight/PV design,
# model formulas, reporting families, and researcher authorisation gates.
# v2.2.2 HOTFIX: enforce model-matrix hierarchy by exact coefficient names
# and values, independent of column order. Explicit diagnostic failures and
# positive/negative synthetic controls retain all scientific safeguards.
# v2.2.3 HOTFIX: check approved-frame/student/school identities separately
# from semantic focal-variable equivalence; require native ordered factors
# only for H1/H3 raw-source copies and preserve protected parent terms.
# v2.2.4 HOTFIX: the S5 descriptive school-enrolment stratifier now uses
# the original protected-RDS school-size counts, not their log-model representation.
# Explicit native-count and multiple-stratum guards prevent a false all-<=500 report.
# This only changes the downstream selection audit, not design matrices or tests.
# No source data or accepted upstream specifications are changed.
# Development source: Script 12 v2.1 reviewed source. This revision SUPERSEDES
# v2.1 for new preflight runs. Earlier Script12/17 results are NOT independent
# confirmation; neither original G14 nor G14A is preregistered.
#
# AUTHORITATIVE: corrected v2.4 RDS; Script08 v1.2; Script09 v1.2;
# Script10 v2.1.1 run_20261119_125225_pid23000;
# Script11 v2.0.1 run_20261119_145146_pid23000;
# protected 274 candidate working-block register; S1–S5 closeouts;
# approved append-only G14A addendum dated 20 November 2026.
#
# 18 outcome-specific interaction tests across MATH / READ / SCIE:
#  Original G14 priority = 9: H1 ESCS x paid work (10 df, O1 + focal),
#     H2 ESCS x weekend digital learning (8 df, O1),
#     H4 ESCS x ICT self-efficacy (1 df, C1).
#  Approved G14A supplementary exploratory = 6:
#     H6 ESCS x HOME ICT resources (1 df, unmodified O1);
#     H7 ESCS x PERCEIVED SCHOOL ICT access quality (1 df, unmodified I1).
#  Original G14 homework descriptive/exploratory = 3:
#     H3 ESCS x homework categories (5 df, O1 + focal).
#  H5 cross-level school digital preparedness is DEFERRED TO G13/HLM;
#  gender/disposition and additional in-school interactions NOT AUTHORISED.
#
# Multiplicity: 9 original G14 BH/BY; separate 6 G14A BH/BY; additional
# full 15-test BH/BY sensitivity; homework 3 exploratory UNADJUSTED.
# The original Script10 48+9 families and Script11 outcomes remain unchanged.
#
# TEN plausible values, final W_FSTUWT and 80 Fay-BRR replicate weights
# (rho=0.5, mse=TRUE); validated PV pooling, covariance, D1/Reiter or
# Barnard-Rubin coefficient inference. Strict same-student reduced/full fits.
# No imputation, category collapsing, significance-driven selection, or HLM.
# PISA cross-sectional estimates are adjusted ASSOCIATIONS, not causal effects.
#
# INSTALL (archive prior file in versioned location FIRST):
# scripts/2022/06_inferential_modeling/
#   12_design_based_ESCS_moderation_preflight_and_estimation.R
#
# R CONSOLE FROM REPOSITORY ROOT:
# source('scripts/2022/06_inferential_modeling/12_design_based_ESCS_moderation_preflight_and_estimation.R', echo=FALSE)
# script12_preflight <- run_stage2_script12(mode='preflight')
# Sourcing DOES NOT estimate or preflight. A fresh source-bound v2.2.4 preflight
# and signed researcher policy are REQUIRED before separate estimation.
# =============================================================================

s12_abort <- function(ok, message) {
  if (!isTRUE(ok)) stop(paste0('SCRIPT12 CONTROLLED STOP: ',message),call.=FALSE)
  invisible(TRUE)
}
s12_md5 <- function(p) {
  s12_abort(length(p)==1L && is.character(p) && !is.na(p) && file.exists(p),
            paste('Required protected file missing:',p))
  unname(tools::md5sum(p))
}
s12_script_dir <- function() 'scripts/2022/06_inferential_modeling'
s12_script_path <- function() file.path(s12_script_dir(),
                                        '12_design_based_ESCS_moderation_preflight_and_estimation.R')
s12_runs <- function() {
  root <- 'output/private/inferential_modeling/2022'
  list(
    script08=file.path(root,'design_based_regression_engine_validation',
                       'run_20261118_211531_pid23000'),
    script09=file.path(root,'inferential_testing_reporting_validation',
                       'run_20261119_080107_pid23000'),
    script10=file.path(root,'primary_design_based_regression',
                       'run_20261119_125225_pid23000'),
    script11_preflight=file.path(root,'secondary_design_based_robustness',
                                 'run_20261119_134022_pid23000'),
    script11=file.path(root,'secondary_design_based_robustness',
                       'run_20261119_145146_pid23000'))
}
s12_paths <- function(runs) {
  meta <- 'data/private/metadata/2022'
  sdir <- s12_script_dir()
  c(
    Script12_source=s12_script_path(),
    Script10_source=file.path(sdir,'10_primary_design_based_regression_and_diagnostics.R'),
    Script11_source=file.path(sdir,'11_secondary_design_based_models_and_robustness_validation.R'),
    G14_specification_decisions=file.path(meta,'stage2_script06_specification_decisions.csv'),
    G14_approved_addendum=file.path(meta,
                                    'Stage2_G14_Moderation_Specification_Addendum_APPROVED_20261120.md'),
    Canonical_variable_mapping=file.path(meta,'pisa2022_variable_mapping_table_final.csv'),
    Working_blocks_register=file.path(meta,'pisa2022_274_variable_final_working_blocks.csv'),
    v24_RDS='data/private/processed/2022/pisa2022_stage2_inferential_base_v2_4_measurement_corrected.rds',
    Script10_handoff=file.path(runs$script10,'19_SCRIPT10_ESTIMATION_HANDOFF_REVIEW_GATED.rds'),
    Script11_preflight_handoff=file.path(runs$script11_preflight,'12_SCRIPT11_PREFLIGHT_HANDOFF_NOT_AUTHORISED.rds'),
    Script11_handoff=file.path(runs$script11,'33_SCRIPT11_ESTIMATION_HANDOFF_REVIEW_PENDING.rds'),
    Script11_checks=file.path(runs$script11,'01_SCRIPT11_IMPLEMENTATION_CHECKS.csv'),
    Script11_manifest=file.path(runs$script11,'02_PROTECTED_SOURCE_MANIFEST.csv'),
    Script11_secondary_progress=file.path(runs$script11,'07_SECONDARY_FIT_PROGRESS.csv'),
    Script11_matched_progress=file.path(runs$script11,'22_PAIRED_FIT_PROGRESS.csv'),
    Script10_primary_results=file.path(runs$script10,'08_PRIMARY_48_BH_BY_ACTUAL_TESTS_REVIEW_GATED.csv'),
    Script10_U1_results=file.path(runs$script10,'09_SECONDARY_9_U1_BLOCK_TESTS_REVIEW_GATED.csv'),
    Sensitivity_decision_register=file.path(meta,'Stage2_S1_to_S5_Targeted_Sensitivity_Closeout_Decisions_20261119.csv'),
    Sensitivity_handoff=file.path(meta,'Stage2_Sensitivity_Completion_and_Script12_Handoff_20261119.md'),
    S1_closeout=file.path(meta,'Stage2_S1_ICT_Feedback_Specification_Sensitivity_Closeout_20261119.md'),
    S2_closeout=file.path(meta,'Stage2_S2_School_Resource_Robustness_Closeout_20261119.md'),
    S3_closeout=file.path(meta,'Stage2_S3_M2_Closeout_Addendum_20261119.md'),
    S4_closeout=file.path(meta,'Stage2_S4_Alternative_ICT_Measurements_Closeout_20261119.md'),
    S5_closeout=file.path(meta,'Stage2_S5_Complete_Case_Selection_Closeout_20261119.md'))
}
s12_expected_hashes <- function() c(
  v24_RDS='0bc0acaa5df72ef57b307727568261b2',
  Canonical_variable_mapping='a824fcaca7c95a8b9a72fc7f77911c99',
  G14_approved_addendum='eea1179fbb04786c7f245f3e00fa2adf',
  Working_blocks_register='8a763bae5cd1dea8d1b868b22b09ee78',
  Script10_handoff='df61e2d66c1c9db5a1b691f63e255bd6',
  Script11_handoff='9843bec1445fc52e3856813e6fb24a89')

# Fixed inventory from original G14 plus the separately approved G14A addendum.
# NEVER infer additional family membership or add outcomes from observed p values.
s12_plan <- function() {
  families <- data.frame(
    decision=c('H1','H2','H4','H3','H6','H7'),
    family_id=c('G14_H1_PAID_WORK','G14_H2_WEEKEND_DIGITAL',
                'G14_H4_ICT_SELF_EFFICACY','G14_H3_HOMEWORK',
                'G14A_H6_HOME_ICT_RESOURCES','G14A_H7_SCHOOL_ICT_QUALITY'),
    source_variable=c('stdv_work_for_pay',
                      'st_digital_learning_weekend_hours','icdv_ict_self_efficacy',
                      'st_total_homework_time_all_subjects','stdv_ict_resources',
                      'icdv_ict_access_quality'),
    base_model=c('O1_out_of_school_core','O1_out_of_school_core',
                 'C1_combined_ict_core','O1_out_of_school_core',
                 'O1_out_of_school_core','I1_in_school_core'),
    learning_context=c('out_of_school_economic_constraint',
                       'out_of_school_academic_ICT','cross_context_ICT_capability',
                       'out_of_school_home_learning_time','out_of_school_home_resources',
                       'in_school_student_perceived_access_quality'),
    interaction_df_expected=c(10L,8L,1L,5L,1L,1L),
    measurement_interpretation=c(
      'PAID_WORK_FREQUENCY_TIMES_PER_WEEK_NOT_HOURS',
      'USUAL_HOURS_PER_WEEKEND_DAY_NOMINAL_BINS_NOT_WEEKEND_TOTAL',
      'ICT_SELF_EFFICACY_CONTINUOUS_INDEX_ORIGINAL_UNITS',
      'TOTAL_HOMEWORK_TIME_ORDERED_CATEGORIES_NOT_MEASURED_HOURS',
      'HOME_ICT_RESOURCES_CONTINUOUS_INDEX_NOT_A_DIRECT_RESOURCE_INTERVENTION',
      'STUDENT_REPORTED_PERCEIVED_SCHOOL_ICT_QUALITY_NOT_SCHOOL_HARDWARE'),
    family_role=c(rep('G14_PRIORITY_THEORY_LED_POST_PRIOR_ANALYSIS',3L),
                  'SECONDARY_EXPLORATORY',rep('G14A_SUPPLEMENTARY_EXPLORATORY_POST_RESULTS',2L)),
    multiplicity_family=c(rep('ORIGINAL_G14_NINE',3L),'HOMEWORK_THREE_UNADJUSTED',
                          'ADDENDUM_G14A_SIX','ADDENDUM_G14A_SIX'),
    prior_analysis_status=c(rep('ORIGINAL_G14_CANDIDATES_POST_PRIOR_ANALYSIS',4L),
                            rep('APPROVED_G14A_AFTER_SCRIPT10_11_RESULTS_NOT_INDEPENDENT',2L)),
    stringsAsFactors=FALSE)
  out<-do.call(rbind,lapply(c('MATH','READ','SCIE'),function(dom) {
    z<-families; z$outcome<-dom; z
  }))
  out$hypothesis_id<-ifelse(out$decision %in% c('H6','H7'),
                            paste0('G14A-',out$decision,'-',out$outcome),
                            paste(out$family_id,out$outcome,sep='__'))
  rownames(out)<-NULL
  s12_abort(nrow(out)==18L && !anyDuplicated(out$hypothesis_id) &&
              length(unique(out$source_variable))==6L &&
              identical(as.integer(table(factor(out$multiplicity_family,
                                                levels=c('ORIGINAL_G14_NINE','ADDENDUM_G14A_SIX',
                                                         'HOMEWORK_THREE_UNADJUSTED')))),c(9L,6L,3L)) &&
              setequal(out$hypothesis_id[out$decision %in% c('H6','H7')],
                       c(paste0('G14A-H6-',c('MATH','READ','SCIE')),
                         paste0('G14A-H7-',c('MATH','READ','SCIE')))),
            'Approved G14/G14A 18-test inventory or family memberships changed.')
  out
}

# Approved source must be identical to the separately signed append-only file.
s12_read_G14_addendum <- function(path) {
  x<-paste(readLines(path,warn=FALSE,encoding='UTF-8'),collapse='\n')
  needed<-c('Moderation-Specification Addendum (APPROVED)',
            'NOT AUTHORISED FOR ESTIMATION','G14A-H6-MATH','G14A-H6-READ',
            'G14A-H6-SCIE','G14A-H7-MATH','G14A-H7-READ','G14A-H7-SCIE',
            'O1_out_of_school_core','I1_in_school_core',
            'Six-test supplementary exploratory BH/BY reporting family',
            'Combined 15-test BH/BY sensitivity reporting',
            'Substantive moderation estimation')
  s12_abort(all(vapply(needed,function(z)grepl(z,x,fixed=TRUE),logical(1))),
            'Signed approved G14A document lacks required scope, dates or exact IDs.')
  s12_abort(requireNamespace('digest',quietly=TRUE),
            'Install digest to verify the approved G14A SHA-256 provenance pin.')
  actual<-digest::digest(file=path,algo='sha256')
  expected<-'2fe4061bda7ac2f10629284b08141dbc437f6c33d42d4cb76f1f6a5c3a5999f8'
  s12_abort(identical(actual,expected),
            'Approved G14A addendum SHA-256 changed from the archived signed file.')
  data.frame(document='G14A_APPROVED_APPEND_ONLY',
             sha256=actual,approval_date='2026-11-20',
             permitted_activity='SCRIPT12_V2_2_DEVELOPMENT_AND_PREFLIGHT_ONLY',
             no_estimation_without_new_policy=TRUE,
             noncausal_post_prior_analysis=TRUE,stringsAsFactors=FALSE)
}

s12_read_G14 <- function(path) {
  d <- utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
  s12_abort(all(c('decision_id','proposed_decision','researcher_status',
                  'researcher_decision_override') %in% names(d)),
            'Original G14 decision register has unexpected schema.')
  x <- d[!is.na(d$decision_id)&d$decision_id=='G14',,drop=FALSE]
  s12_abort(nrow(x)==1L && identical(x$researcher_status,'APPROVED') &&
              grepl('APPROVED G14 MODERATION PRIORITIES',x$proposed_decision,fixed=TRUE),
            'G14 source approval not independently established.')
  declared <- x$proposed_decision
  all_names <- c('paid work','weekend digital','ICT self-efficacy','homework time',
                 'H5','not approved fitted')
  # Explicitly lowercase BOTH sides before fixed matching. In base R,
  # fixed=TRUE overrides ignore.case=TRUE, so the earlier test falsely
  # rejected the original approved text containing uppercase 'NOT'.
  # Preserve all six concept gates; NEVER alter the approved G14 CSV.
  declared_lower <- tolower(declared)
  required_lower <- tolower(all_names)
  found <- vapply(required_lower,function(n)
    grepl(n,declared_lower,fixed=TRUE),logical(1))
  s12_abort(all(found),paste0(
    'Original G14 required scope phrase(s) absent: ',
    paste(all_names[!found],collapse=', '),
    '. Inspect the approved G14 source; do not edit metadata to pass this check.'))
  data.frame(decision_id=x$decision_id,
             researcher_status=x$researcher_status,
             approval_text=x$proposed_decision,
             researcher_rationale=x$researcher_decision_override,
             scope='CANDIDATE_PRIORITIES_ONLY_NOT_FORMULA_SIGNOFF_NOT_PREREGISTRATION',
             contains_prior_analysis=TRUE,stringsAsFactors=FALSE)
}

# Import current Script10/11 function definitions without auto-execution;
# reuse validated v2.4 loader, PISA inferential engine and full-covariance checks.
s12_load <- function(paths,runs) {
  env10<-new.env(parent=globalenv())
  assign('RUN_SCRIPT10_AUTOMATICALLY',FALSE,envir=env10)
  sys.source(paths[['Script10_source']],envir=env10)
  env11<-new.env(parent=globalenv())
  assign('RUN_SCRIPT11_AUTOMATICALLY',FALSE,envir=env11)
  sys.source(paths[['Script11_source']],envir=env11)
  s12_abort(all(vapply(c('s10_inputs','s10_load_upstream','s10_frame'),
                       function(z)is.function(env10[[z]]),logical(1))) &&
              all(vapply(c('s11_inputs','s11_primary_reference','s11_fit_diagnostics',
                           's11_secondary_coefficients'),
                         function(z)is.function(env11[[z]]),logical(1))),
            'Current Script10/11 functions are missing/incompatible.')
  loaded<-env10$s10_load_upstream(env10$s10_inputs(
    runs$script08,runs$script09,paths[['Script10_source']]))
  loaded$env10<-env10
  ref<-env11$s11_primary_reference(env11$s11_inputs(env11$s11_runs()),loaded,
                                   env11$s11_runs())
  list(loaded=loaded,env10=env10,env11=env11,reference=ref)
}
s12_validate_lineage <- function(paths,runs,loaded) {
  h10<-readRDS(paths[['Script10_handoff']]); h11<-readRDS(paths[['Script11_handoff']]);
  h11p<-readRDS(paths[['Script11_preflight_handoff']]);
  c11<-utils::read.csv(paths[['Script11_checks']],stringsAsFactors=FALSE)
  m11<-utils::read.csv(paths[['Script11_manifest']],stringsAsFactors=FALSE)
  sp<-utils::read.csv(paths[['Script11_secondary_progress']],stringsAsFactors=FALSE)
  mp<-utils::read.csv(paths[['Script11_matched_progress']],stringsAsFactors=FALSE)
  t48<-utils::read.csv(paths[['Script10_primary_results']],stringsAsFactors=FALSE)
  t9<-utils::read.csv(paths[['Script10_U1_results']],stringsAsFactors=FALSE)
  s12_abort(identical(h10$version,'script10_v2_1_1') &&
              identical(h10$status,'PASS_SCRIPT10_ESTIMATION_CROSSCHECKED_RESEARCHER_REVIEW_PENDING') &&
              identical(h11$version,'script11_v2_0_1') &&
              identical(h11$status,'PASS_SCRIPT11_SECONDARY_ESTIMATION_REVIEW_PENDING') &&
              identical(h11$mode,'estimate') &&
              identical(h11$script10_run,runs$script10) &&
              identical(h11p$version,'script11_v2_0_1') &&
              identical(h11p$status,'PASS_SCRIPT11_PREFLIGHT_ONLY_NO_ESTIMATES') &&
              identical(h11$substantive_models_estimated,TRUE) &&
              identical(h11$publication_ready,FALSE) &&
              nrow(c11)==28L && all(c11$status=='PASS') &&
              nrow(sp)==41L && nrow(mp)==18L &&
              all(sp$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED') &&
              all(mp$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED') &&
              nrow(t48)==48L && nrow(t9)==9L &&
              identical(loaded$loaded$bundle$specifications$version,'script08_v1_2_v24_masks') &&
              identical(loaded$loaded$h08$canonical_data_md5,
                        '0bc0acaa5df72ef57b307727568261b2') &&
              identical(loaded$loaded$h08$canonical_mapping_md5,
                        'a824fcaca7c95a8b9a72fc7f77911c99'),
            'Current v2.4 Script08–11 estimations, statuses or families are inconsistent.')
  s12_abort(all(m11$unchanged) &&
              identical(s12_md5(paths[['Script11_source']]),
                        as.character(m11$md5_before[m11$role=='Script11_source'])),
            'Script11 source or its accepted-source manifest changed.')
  invisible(TRUE)
}

s12_valid <- function(x) {
  if(is.factor(x)) !is.na(x) else if(is.numeric(x)) is.finite(x)
  else rep(FALSE,length(x))
}
# Compare native categorical responses without silently using factor integer codes.
# G10's weekend-learning transformation changes ordered -> nominal, but must
# preserve every labelled answer and level in the same order.
s12_source_matches_view <- function(source,view,allow_order_change=FALSE) {
  if(is.factor(source) || is.factor(view)) {
    if(!is.factor(source) || !is.factor(view)) return(FALSE)
    return(identical(levels(source),levels(view)) &&
             identical(as.character(source),as.character(view)) &&
             (allow_order_change || identical(is.ordered(source),is.ordered(view))))
  }
  is.numeric(source) && is.numeric(view) &&
    identical(as.numeric(source),as.numeric(view))
}
s12_source_equivalence_fixture <- function() {
  x <- ordered(c('None','Low','High','None'),levels=c('None','Low','High'))
  y <- factor(as.character(x),levels=levels(x),ordered=FALSE)
  z <- ordered(c('None','High','Low','None'),levels=levels(x))
  isTRUE(s12_source_matches_view(x,x)) &&
    isTRUE(s12_source_matches_view(x,y,allow_order_change=TRUE)) &&
    !s12_source_matches_view(x,y) && !s12_source_matches_view(x,z) &&
    isTRUE(s12_source_matches_view(c(1,NA_real_,3),c(1,NA_real_,3)))
}

s12_focal_sources <- function(paths,loaded,plan) {
  # Six named G14/G14A sources. The original RDS is read, not modified.
  view<-loaded$bundle$analysis_view
  raw<-readRDS(paths[['v24_RDS']])
  s12_abort(is.data.frame(raw) && nrow(raw)==nrow(view) && nrow(view)==8096L,
            'Locked v2.4 RDS and validated analysis view have different rows.')
  required<-unique(plan$source_variable)
  s12_abort(identical(required,c('stdv_work_for_pay',
                                 'st_digital_learning_weekend_hours','icdv_ict_self_efficacy',
                                 'st_total_homework_time_all_subjects','stdv_ict_resources',
                                 'icdv_ict_access_quality')) && all(required %in% names(raw)),
            'Exact six-variable G14/G14A inventory is missing in corrected RDS.')
  if('student_id' %in% names(raw)) {
    s12_abort(!anyDuplicated(as.character(raw$student_id)) &&
                !anyNA(raw$student_id) && !anyNA(view$student_id),
              'Cannot uniquely identify original student records.')
    ix<-match(as.character(view$student_id),as.character(raw$student_id))
    s12_abort(!anyNA(ix) && !anyDuplicated(ix),
              'v2.4 original student IDs do not match the current view.')
    alignment<-'EXACT_STUDENT_ID_AND_112_DESIGN_PV_ANCHORS'
  } else {
    ix<-seq_len(nrow(view))
    alignment<-'ORIGINAL_ROW_ORDER_AND_112_DESIGN_PV_ANCHORS'
  }
  a<-unique(c('W_FSTUWT',loaded$env08$stage2_p2_rep_columns(),
              unlist(lapply(c('MATH','READ','SCIE'),
                            loaded$env08$stage2_p2_pv_columns),use.names=FALSE),'stdv_escs_index'))
  s12_abort(length(a)==112L && all(a %in% names(raw)) &&
              all(a %in% names(view)),
            'Cannot independently verify the full 112 design/PV/ESCS anchors.')
  matching<-vapply(a,function(nm)
    identical(as.numeric(raw[[nm]][ix]),as.numeric(view[[nm]])),logical(1))
  s12_abort(all(matching),paste('RDS/view mismatch:',
                                paste(a[!matching],collapse=', ')))
  if('school_id' %in% names(raw))
    s12_abort(identical(as.character(raw$school_id[ix]),
                        as.character(view$school_id)),
              'Original school IDs and current view do not agree.')
  source<-lapply(required,function(nm) raw[[nm]][ix]);names(source)<-required
  for(nm in intersect(required,names(view))) {
    # Native ordered factors cannot pass an is.numeric() guard; comparing
    # their as.numeric() values would wrongly interpret level positions as
    # questionnaire measurements. G10 weekend copying may drop orderedness
    # ONLY, while retaining literal category labels and their ordering.
    allow_order_change <- identical(nm,'st_digital_learning_weekend_hours')
    s12_abort(s12_source_matches_view(source[[nm]],view[[nm]],
                                      allow_order_change=allow_order_change),
              paste('Original/validated G14 focal categories or values disagree:',nm))
  }
  provenance<-do.call(rbind,lapply(required,function(nm) {
    x<-source[[nm]]
    data.frame(variable=nm,original_class=paste(class(x),collapse='/'),
               original_levels=if(is.factor(x))paste(levels(x),collapse=' | ') else '',
               original_available=sum(s12_valid(x)),
               original_missing=sum(!s12_valid(x)),
               in_approved_view=nm %in% names(view),alignment=alignment,
               verified_anchor_columns=length(a),source_values_not_modified=TRUE,
               stringsAsFactors=FALSE)
  }))
  # Preserve separately verified school-type category for S5-like selection.
  selection_names<-intersect(c('scdv_school_type_public_private',
                               'scdv_school_size'),names(raw))
  selection_columns<-lapply(selection_names,function(nm)raw[[nm]][ix])
  names(selection_columns)<-selection_names
  list(columns=source,provenance=provenance,alignment=alignment,
       selection_columns=selection_columns)
}
s12_nominal_copy <- function(x,expected,name) {
  s12_abort(is.factor(x) && is.ordered(x) &&
              identical(levels(x),expected),
            paste('Ordered questionnaire coding/labels need review:',name))
  z<-factor(as.character(x),levels=levels(x),ordered=FALSE)
  z<-stats::`contrasts<-`(z,value=stats::contr.treatment(levels(z),base=1L))
  s12_abort(!is.ordered(z) && identical(levels(z),levels(x)) &&
              identical(as.character(z),as.character(x)),
            paste('Nominal analysis-copy changed source responses:',name))
  z
}
s12_weighted_quantile <- function(x,w,p) {
  s12_abort(length(x)==length(w) && all(is.finite(x)) &&
              all(is.finite(w)&w>0),
            'Weighted ESCS quantile has missing/invalid values.')
  ix<-order(x,seq_along(x));x<-x[ix];w<-w[ix]
  cw<-cumsum(w)/sum(w)
  vapply(p,function(a)x[which(cw>=a)[1L]],numeric(1))
}
s12_fake_fixture <- function() {
  x<-ordered(c('No','Low','High','No','Low','High'),
             levels=c('No','Low','High'))
  o<-x
  z<-s12_nominal_copy(x,c('No','Low','High'),'SYNTHETIC')
  w<-c(1,2,3,2,1,4);e<-c(-2,-1,0,.5,1,2)
  ec<-e-sum(e*w)/sum(w)
  mm<-stats::model.matrix(~z);g<-mm[,-1,drop=FALSE]
  ref<-stats::model.matrix(~z*ec)
  isTRUE(all.equal(unname(g*ec),unname(ref[,grep(':',colnames(ref)),drop=FALSE]),
                   tolerance=1e-12,check.attributes=FALSE)) &&
    identical(x,o) && !is.ordered(z)
}

# Validate exact hierarchy by COEFFICIENT NAME, not by presentation order.
# Model-matrix column positions are not themselves part of the scientific
# specification.  No unrelated, omitted, duplicated or altered column is
# allowed. All checks are independent and failures identify the exact gate.
s12_hierarchy_diagnostics <- function(p0,p1,G,cz,interaction) {
  X0<-p0$x; X1<-p1$x
  x0_names<-colnames(X0);x1_names<-colnames(X1)
  expected<-c(x0_names,interaction)
  valid_names<-!is.null(x0_names) && !is.null(x1_names) &&
    !anyNA(expected) && !anyNA(x1_names) &&
    !anyDuplicated(expected) && !anyDuplicated(x1_names)
  same_rows<-nrow(X0)==nrow(X1) && nrow(X0)==nrow(G) &&
    nrow(X0)==length(cz)
  exact_columns<-valid_names && length(x1_names)==length(expected) &&
    setequal(x1_names,expected)
  same_lower_order<-FALSE
  product_exact<-FALSE
  if(same_rows && valid_names && all(x0_names %in% x1_names)) {
    same_lower_order<-isTRUE(all.equal(
      unname(X0[,x0_names,drop=FALSE]),
      unname(X1[,x0_names,drop=FALSE]),tolerance=1e-12))
  }
  if(same_rows && valid_names && all(interaction %in% x1_names) &&
     ncol(G)==length(interaction)) {
    expected_product<-sweep(G,1L,cz,'*')
    product_exact<-isTRUE(all.equal(
      unname(X1[,interaction,drop=FALSE]),
      unname(expected_product),tolerance=1e-12))
  }
  checks<-c(
    coefficient_names_unique=valid_names,
    matching_observation_rows=same_rows,
    under_80_parameters=ncol(X1)<80L,
    reduced_full_column_set_exact=exact_columns,
    reduced_full_lower_order_values_identical=same_lower_order,
    interaction_columns_equal_centred_products=product_exact,
    reduced_full_matrix_full_rank=(qr(X0)$rank==ncol(X0) &&
                                     qr(X1)$rank==ncol(X1)))
  list(ok=all(checks),checks=checks,
       missing_columns=if(valid_names)setdiff(expected,x1_names) else NA_character_,
       unexpected_columns=if(valid_names)setdiff(x1_names,expected) else NA_character_,
       dimensions=paste0(nrow(X0),'x',ncol(X0),' -> ',nrow(X1),'x',ncol(X1)),
       reduced_rank=qr(X0)$rank,moderated_rank=qr(X1)$rank)
}
s12_assert_hierarchy <- function(p0,p1,G,cz,interaction,hypothesis_id) {
  result<-s12_hierarchy_diagnostics(p0,p1,G,cz,interaction)
  if(!result$ok) {
    bad<-names(result$checks)[!result$checks]
    detail<-c(paste('failed:',paste(bad,collapse=', ')),
              paste('dimensions:',result$dimensions),
              paste('ranks:',result$reduced_rank,'and',result$moderated_rank),
              if(length(result$missing_columns))
                paste('missing:',paste(result$missing_columns,collapse=', ')),
              if(length(result$unexpected_columns))
                paste('unexpected:',paste(result$unexpected_columns,collapse=', ')))
    s12_abort(FALSE,paste0('Exact hierarchical extension failed for ',
                           hypothesis_id,' [',paste(detail,collapse='; '),
                           ']. No models fitted. Do NOT alter protected source data or weaken rank checks.'))
  }
  invisible(result)
}
# Structural fixture independent of PISA data. A permutation of coefficient
# columns must pass; incorrect coefficients, extras and loss of rank must fail.
s12_hierarchy_fixture <- function() {
  z<-c(-2,-1.2,-.5,0,.4,.7,1.3,1.9)
  g<-c(0,1,0,1,0,1,0,1)
  prod<-z*g
  X0<-cbind('(Intercept)'=rep(1,length(z)),ESCS=z,focal=g)
  X1<-cbind(X0,s12_es_interaction_01=prod)
  G<-matrix(g,ncol=1L)
  s<-function(a,b) s12_hierarchy_diagnostics(list(x=a),list(x=b),
                                             G,z,'s12_es_interaction_01')$ok
  reordered<-X1[,c('s12_es_interaction_01','focal','(Intercept)','ESCS'),drop=FALSE]
  wrong_lower<-reordered;wrong_lower[2L,'focal']<-0
  wrong_product<-reordered;wrong_product[2L,'s12_es_interaction_01']<-0
  extra<-cbind(reordered,UNAUTHORISED=z^2)
  missing<-reordered[,colnames(reordered)!='focal',drop=FALSE]
  singular<-reordered;singular[,'s12_es_interaction_01']<-0
  s(X0,X1) && s(X0,reordered) &&
    !s(X0,wrong_lower) && !s(X0,wrong_product) &&
    !s(X0,extra) && !s(X0,missing) && !s(X0,singular)
}

# The Script10 model-frame extractor may retain harmless R attributes on an
# otherwise semantically identical factor or numeric predictor. Comparing the
# entire object with identical() would conflate labels/formatting metadata with
# actual response values. The 112 protected PV/design/ESCS anchors and original
# source agreement have already been checked by s12_focal_sources().
# Here student/school membership and ORDER must match exactly; categorical
# factor level labels, class/orderedness, and response values must agree;
# numeric values must agree exactly. No student IDs/rows are written to disk.
s12_verify_and_attach_focal <- function(d,view,x_all,mask,name,decision) {
  s12_abort(is.data.frame(d) && is.logical(mask) && !anyNA(mask) &&
              length(mask)==nrow(view) && nrow(d)==sum(mask),
            paste('Approved frame and proposed mask sizes differ:',name))
  actual_student<-as.character(d$student_id)
  expected_student<-as.character(view$student_id[mask])
  actual_school<-as.character(d$school_id)
  expected_school<-as.character(view$school_id[mask])
  s12_abort(!anyNA(actual_student) && !anyDuplicated(actual_student),
            paste('Missing or duplicate student IDs within approved frame:',name))
  if(!identical(actual_student,expected_student)) {
    s12_abort(FALSE,paste0(
      'Approved reference student ID membership/order differs for ',name,
      '; same_membership=',setequal(actual_student,expected_student),
      '; n=',length(actual_student),'. No IDs exported.'))
  }
  if(!identical(actual_school,expected_school)) {
    s12_abort(FALSE,paste0(
      'Approved reference school ID mapping/order differs for ',name,
      '; same_membership=',setequal(actual_school,expected_school),
      '; n=',length(actual_school),'. No IDs exported.'))
  }
  target<-x_all[mask]
  if(name %in% names(d)) {
    semantically_equal<-s12_source_matches_view(d[[name]],target)
    s12_abort(semantically_equal,paste0(
      'Focal response values/class/levels differ from protected source for ',
      name,' [approved_frame_class=',paste(class(d[[name]]),collapse='/'),
      '; locked_source_class=',paste(class(target),collapse='/'),
      ']. Do not change source data.'))
    # Only H1/H3 use a newly introduced lower-order categorical term.
    # Restore their original RDS factor attributes in the LOCAL analysis copy
    # after checking every response and level. Never replace a validated
    # main-effect source in the approved O1/I1/C1 reference models.
    if(decision %in% c('H1','H3') && !identical(d[[name]],target))
      d[[name]]<-target
  } else {
    s12_abort(decision %in% c('H1','H3'),
              paste('An approved reference main-effect predictor is missing:',name))
    d[[name]]<-target
  }
  s12_abort(s12_source_matches_view(d[[name]],target),
            paste('Focal source not preserved after local model-frame construction:',name))
  d
}

# Standalone fixture for semantic equality versus a genuinely different
# response. Source attributes may differ; factor ordering/levels must not.
s12_model_frame_source_fixture <- function() {
  a<-ordered(c('Never','Once','Twice','Never'),
             levels=c('Never','Once','Twice'))
  b<-a;attr(b,'source_label')<-'Verified questionnaire wording'
  altered<-ordered(c('Never','Twice','Twice','Never'),levels=levels(a))
  n<-c(1,NA_real_,2)
  m<-n;attr(m,'source_label')<-'Label attribute only'
  s12_source_matches_view(a,b) && !identical(a,b) &&
    !s12_source_matches_view(a,altered) &&
    s12_source_matches_view(n,m) && !identical(n,m)
}

s12_build <- function(loaded,focal_source,row) {
  bundle<-loaded$bundle; view<-bundle$analysis_view
  model<-row$base_model[[1L]];dom<-row$outcome[[1L]]
  name<-row$source_variable[[1L]];decision<-row$decision[[1L]]
  s12_abort(all(c('student_id','school_id','stdv_escs_index') %in% names(view)),
            'Essential verified view fields are missing.')
  spec<-bundle$specifications$formulas[[model]]
  s12_abort(!is.null(spec) && dom %in% spec$allowed_outcomes &&
              'stdv_escs_index' %in% spec$source_variables,
            paste('G14 reference model lacks approved ESCS main effect:',model))
  # H1/H3 introduce a new categorical lower-order predictor to O1.
  # H2/H4/H6/H7 moderate already-approved lower-order terms (O1/C1/I1).
  # H6/H7 must NOT introduce extra complete-case filtering or new covariates.
  # An ordered original and a nominal alias must never co-enter a model
  # as duplicate representations of the same construct.
  s12_abort(if(decision %in% c('H1','H3'))
    !(name %in% spec$source_variables) else name %in% spec$source_variables,
    paste('Moderation focal/reference overlap differs from approved design:',
          row$hypothesis_id))
  base_mask<-bundle$specifications$model_masks[[paste(model,dom,sep='__')]]
  x_all<-if(name %in% c('st_digital_learning_weekend_hours',
                        'icdv_ict_self_efficacy','stdv_ict_resources','icdv_ict_access_quality') &&
            name %in% names(view)) view[[name]] else focal_source$columns[[name]]
  s12_abort(length(x_all)==nrow(view) && is.logical(base_mask) &&
              !anyNA(base_mask) && all(s12_valid(view$stdv_escs_index)[base_mask]),
            paste('Invalid reference or focal observations:',name))
  valid<-s12_valid(x_all)
  mask<-base_mask & valid
  if(decision %in% c('H6','H7'))
    s12_abort(identical(mask,base_mask),
              'Approved H6/H7 parent already contains focal; extra complete-case loss forbidden.')
  s12_abort(sum(mask)>1000L && all(!mask|base_mask),
            paste('Moderation sample unsuitable:',row$hypothesis_id))
  parent<-loaded$extract(bundle,model,dom,comparison=NULL)
  loaded$env08$stage2_p2_assert_approved_frame(bundle,parent,model,dom)
  ix<-match(which(mask),which(base_mask))
  s12_abort(!anyNA(ix) && length(ix)==sum(mask),
            'Cannot map proposed moderation rows into approved base frame.')
  d<-parent[ix,,drop=FALSE]
  d<-s12_verify_and_attach_focal(d,view,x_all,mask,name,decision)
  for(col in c('W_FSTUWT',loaded$env08$stage2_p2_rep_columns(),
               loaded$env08$stage2_p2_pv_columns(dom)))
    s12_abort(identical(as.numeric(d[[col]]),as.numeric(view[[col]][mask])),
              paste('Proposed sample changed PISA weight or PV:',col))
  source_snapshot<-d[[name]]
  focal<-name
  if(decision=='H1') {
    focal<-'s12_nominal_work_for_pay'
    expected<-c('No work for pay',
                paste0(1:9,' time',ifelse(1:9==1,'','s'),' per week'),
                '10+ times per week')
    s12_abort(!focal %in% names(d),'Work-for-pay model alias already exists.')
    d[[focal]]<-s12_nominal_copy(d[[name]],expected,name)
  } else if(decision=='H3') {
    focal<-'s12_nominal_homework_time'
    expected<-c('Up to 30 minutes','More than 30 minutes to 1 hour',
                'More than 1 hour to 2 hours','More than 2 hours to 3 hours',
                'More than 3 hours to 4 hours','More than 4 hours')
    s12_abort(!focal %in% names(d),'Homework model alias already exists.')
    d[[focal]]<-s12_nominal_copy(d[[name]],expected,name)
  } else if(decision=='H2') {
    s12_abort(is.factor(d[[name]]) && !is.ordered(d[[name]]) &&
                nlevels(d[[name]])==9L && identical(levels(d[[name]])[1L],'None'),
              'Weekend digital learning must retain validated 9-level G10 nominal coding.')
  } else if(decision %in% c('H4','H6','H7')) {
    s12_abort(is.numeric(d[[name]]) && !is.factor(d[[name]]) &&
                all(is.finite(d[[name]])) && stats::sd(d[[name]])>0,
              'Continuous ICT focal measure must retain original finite index and variation.')
  } else s12_abort(FALSE,'Unknown G14 interaction decision.')
  s12_abort(identical(d[[name]],source_snapshot) &&
              length(unique(as.character(d$student_id)))==nrow(d),
            'Original source variable or source student identity changed.')
  w<-as.numeric(d$W_FSTUWT)
  z<-d$stdv_escs_index
  s12_abort(all(is.finite(z)) && all(is.finite(w)&w>0),
            'Cannot centre ESCS on positive final weights.')
  zw<-sum(w*z)/sum(w)
  cz<-z-zw
  focal_weighted_mean<-NA_real_
  if(is.factor(d[[focal]])) {
    v<-d[[focal]]
    s12_abort(!is.ordered(v) && all(as.integer(table(v))>0L),
              paste('Moderation factor has unobserved/unsupported categories:',name))
    s12_abort(identical(unname(as.matrix(stats::contrasts(v))),
                        unname(as.matrix(stats::contr.treatment(levels(v),base=1L)))),
              paste('Source factor treatment/reference contrasts differ:',name))
    d[[focal]]<-v
    mm<-stats::model.matrix(stats::reformulate(focal),d)
    G<-mm[,attr(mm,'assign')==1L,drop=FALSE]
    ref<-levels(v)[1L]
    comparison_levels<-levels(v)[-1L]
  } else {
    v<-as.numeric(d[[focal]]);vbar<-sum(w*v)/sum(w)
    focal_weighted_mean<-vbar
    G<-matrix(v-vbar,ncol=1L,dimnames=list(NULL,focal))
    ref<-NA_character_;comparison_levels<-NA_character_
  }
  k<-ncol(G)
  s12_abort(k==row$interaction_df_expected,
            paste('Expected joint interaction df changed:',row$hypothesis_id))
  interaction<-sprintf('s12_es_interaction_%02d',seq_len(k))
  s12_abort(!any(interaction %in% names(d)),
            'New interaction alias collides with an approved column.')
  for(i in seq_len(k))d[[interaction[i]]]<-as.numeric(cz*G[,i])
  base_terms<-unique(c(spec$source_variables,focal))
  full_terms<-c(base_terms,interaction)
  p0<-loaded$env08$stage2_p2_preflight(d,base_terms,dom)
  p1<-loaded$env08$stage2_p2_preflight(d,full_terms,dom)
  s12_abort(all(colnames(G) %in% p0$coefficients),
            'Expected focal lower-order coefficient mapping missing.')
  s12_assert_hierarchy(p0,p1,G,cz,interaction,row$hypothesis_id)
  s12_abort(identical(as.numeric(survey::degf(
    loaded$env08$stage2_p2_survey_design(d))),79) &&
      79-(ncol(p1$x)-1L)>4,
    'Replicate-based degrees of freedom or residual df unsuitable.')
  meta<-data.frame(hypothesis_id=row$hypothesis_id,family_id=row$family_id,
                   outcome=dom,base_model=model,source_variable=name,decision=decision,
                   focal_analysis_name=focal,source_class=paste(class(source_snapshot),collapse='/'),
                   model_class=paste(class(d[[focal]]),collapse='/'),
                   n_base=sum(base_mask),n_common=nrow(d),
                   schools=length(unique(as.character(d$school_id))),
                   student_retention=nrow(d)/sum(base_mask),
                   final_weight_retention=sum(w)/sum(view$W_FSTUWT[base_mask]),
                   full_sample_student_retention=nrow(d)/nrow(view),
                   full_sample_final_weight_retention=sum(w)/sum(view$W_FSTUWT),
                   focal_reference=ifelse(is.na(ref),'',ref),
                   interaction_df=k,base_p=ncol(p0$x),full_p=ncol(p1$x),
                   ESCS_weighted_mean=zw,focal_weighted_mean=focal_weighted_mean,
                   focal_weighted_sd=if(is.factor(d[[focal]])) NA_real_ else
                     sqrt(sum(w*(as.numeric(d[[focal]])-focal_weighted_mean)^2)/sum(w)),
                   # Explicit exact specifications for substantive researcher sign-off.
                   # The reduced H1/H3 model is O1 PLUS its new focal main effect,
                   # rather than an unchanged refit of original Script 10 O1.
                   reference_source_terms=paste(spec$source_variables,collapse=' | '),
                   reduced_source_terms=paste(base_terms,collapse=' | '),
                   moderated_source_terms=paste(full_terms,collapse=' | '),
                   reduced_design_columns=paste(colnames(p0$x),collapse=' | '),
                   moderated_design_columns=paste(colnames(p1$x),collapse=' | '),
                   reduced_model_status=if(name %in% spec$source_variables)
                     'REFIT_APPROVED_REFERENCE_ON_MODERATION_SAMPLE'
                   else 'APPROVED_REFERENCE_PLUS_NEW_FOCAL_MAIN_EFFECT',
                   design_df=79L,source_values_preserved=TRUE,
                   exact_nested_reduced_and_full=TRUE,
                   comparison='SAME_STUDENTS_DESIGN_PV_AND_SAMPLE_FOR_REDUCED_AND_FULL',
                   inference_role=row$family_role,
                   multiplicity_family=row$multiplicity_family,
                   learning_context=row$learning_context,
                   model_comparison_parent_sample_unchanged=if(decision %in% c('H6','H7'))
                     identical(mask,base_mask) else NA,
                   stringsAsFactors=FALSE)
  map<-data.frame(hypothesis_id=row$hypothesis_id,
                  outcome=dom,interaction_alias=interaction,
                  focal_original_coefficients=colnames(G),
                  focal_category_vs_reference=if(length(comparison_levels)==k)
                    comparison_levels else rep('',k),
                  original_source=name,analysis_focal=focal,
                  factor_reference=ifelse(is.na(ref),'',ref),
                  ESCS_centring=zw,
                  interpretation='PRODUCT_INTERACTION_NOT_CAUSAL',stringsAsFactors=FALSE)
  list(frame=d,base_terms=base_terms,full_terms=full_terms,
       interactions=interaction,pf0=p0,pf1=p1,meta=meta,map=map,
       source_focal_name=name,analysis_focal=focal)
}

s12_rep_support <- function(frame,pf,env08) {
  R<-as.matrix(frame[env08$stage2_p2_rep_columns()]);X<-pf$x
  p<-ncol(X)
  ranks<-vapply(seq_len(ncol(R)),function(j) {
    ix<-R[,j]>0
    if(sum(ix)<p)return(0L)
    as.integer(qr(sweep(X[ix,,drop=FALSE],1L,sqrt(R[ix,j]),'*'),tol=1e-7)$rank)
  },integer(1))
  sc<-as.character(frame$school_id)
  pos_sch<-vapply(seq_len(ncol(R)),function(j)
    length(unique(sc[R[,j]>0])),integer(1))
  s12_abort(ncol(R)==80L && all(ranks==p) && all(pos_sch>=100L),
            'Moderation model loses rank/school support in a Fay-BRR replicate.')
  w<-frame$W_FSTUWT
  ws<-as.numeric(rowsum(w,sc,reorder=FALSE))
  X<-X[,colnames(X)!='(Intercept)',drop=FALSE]
  ww<-w/sum(w);m<-colSums(X*ww)
  XC<-sweep(X,2L,m,'-');sd<-sqrt(colSums(XC^2*ww))
  s12_abort(all(sd>0 & is.finite(sd)),'Zero-variance moderation design column.')
  Z<-sweep(XC,2L,sd,'/')
  ev<-eigen(crossprod(Z,Z*ww),symmetric=TRUE,only.values=TRUE)$values
  s12_abort(min(ev)>0 && all(is.finite(ev)),
            'Moderation design has singular weighted predictor correlation.')
  list(min_replicate_rank=min(ranks),replicate_rank_failures=sum(ranks<p),
       min_positive_replicate_schools=min(pos_sch),
       min_positive_replicate_students=min(colSums(R>0)),
       max_school_final_weight_share=max(ws)/sum(ws),
       weighted_predictor_condition=sqrt(max(ev)/min(ev)))
}

# Continuous-variable joint support is NOT inferred from separate marginal
# quantiles. Create a genuine ESCS x focal 3x3 audit; thresholds are diagnostics
# and cannot be used to recode, select observations, or claim causal overlap.
s12_overlap <- function(b,row) {
  d<-b$frame;w<-as.numeric(d$W_FSTUWT)
  e<-as.numeric(d$stdv_escs_index)
  eq<-s12_weighted_quantile(e,w,c(1/3,2/3))
  s12_abort(diff(eq)>0,'Cannot define three ESCS support tertiles.')
  eg<-cut(e,c(-Inf,eq,Inf),labels=c('Lower','Middle','Upper'),
          include.lowest=TRUE)
  f<-d[[b$analysis_focal]]
  numeric_focal<-is.numeric(f) && !is.factor(f)
  distinguishable<-TRUE
  if(numeric_focal) {
    fq<-s12_weighted_quantile(as.numeric(f),w,c(1/3,2/3))
    distinguishable<-isTRUE(diff(fq)>0)
    if(distinguishable) {
      fg<-cut(as.numeric(f),c(-Inf,fq,Inf),
              labels=c('Lower focal','Middle focal','Upper focal'),
              include.lowest=TRUE)
      flevels<-levels(fg)
    } else {
      # Explicit audit hold, not an improvised factor collapse.
      fg<-factor(rep('UNDEFINED_FOCAL_TERTILES',nrow(d)),
                 levels='UNDEFINED_FOCAL_TERTILES')
      flevels<-levels(fg)
    }
  } else {
    s12_abort(is.factor(f),'Focal support requires categorical or numeric index.')
    fg<-f;flevels<-levels(f)
    fq<-c(NA_real_,NA_real_)
  }
  rows<-list()
  for(fl in flevels)for(g in levels(eg)) {
    yes<-!is.na(eg) & !is.na(fg) & as.character(eg)==g &
      as.character(fg)==fl
    wt<-w[yes];n<-sum(yes)
    schools<-length(unique(as.character(d$school_id[yes])))
    rows[[length(rows)+1L]]<-data.frame(
      hypothesis_id=row$hypothesis_id,family_id=row$family_id,
      outcome=row$outcome,source_variable=row$source_variable,
      multiplicity_family=row$multiplicity_family,
      support_kind=if(numeric_focal) 'WEIGHTED_3x3_CONTINUOUS_JOINT_TERTILES'
      else 'ESCS_TERTILE_x_FULL_ORIGINAL_FACTOR_LEVELS',
      ESCS_tertile=g,focal_level=fl,
      focal_cut_lower=if(numeric_focal)fq[1] else NA_real_,
      focal_cut_upper=if(numeric_focal)fq[2] else NA_real_,
      focal_tertiles_distinct=distinguishable,
      unweighted_students=n,supporting_schools=schools,
      final_weight_mass=sum(wt),final_weight_share=sum(wt)/sum(w),
      within_cell_kish_n=if(n>0L)sum(wt)^2/sum(wt^2) else 0,
      numeric_focal_within_cell_p10=if(numeric_focal && n>0L)
        s12_weighted_quantile(as.numeric(f)[yes],wt,.1) else NA_real_,
      numeric_focal_within_cell_p50=if(numeric_focal && n>0L)
        s12_weighted_quantile(as.numeric(f)[yes],wt,.5) else NA_real_,
      numeric_focal_within_cell_p90=if(numeric_focal && n>0L)
        s12_weighted_quantile(as.numeric(f)[yes],wt,.9) else NA_real_,
      small_cell_n_under_30=n<30L,
      blocking_low_support=!distinguishable || n<10L || schools<5L,
      interpretation='DESCRIPTIVE_SUPPORT_ONLY_NOT_CAUSAL_OVERLAP_OR_MODEL_SELECTION',
      stringsAsFactors=FALSE)
  }
  do.call(rbind,rows)
}

s12_weighted_cor <- function(x,y,w) {
  xbar<-sum(x*w)/sum(w);ybar<-sum(y*w)/sum(w)
  num<-sum(w*(x-xbar)*(y-ybar))
  den<-sqrt(sum(w*(x-xbar)^2)*sum(w*(y-ybar)^2))
  if(den>0)num/den else NA_real_
}

s12_continuous_diagnostics <- function(b,row,support) {
  d<-b$frame; f<-d[[b$analysis_focal]]
  if(!is.numeric(f) || is.factor(f))return(NULL)
  e<-as.numeric(d$stdv_escs_index);f<-as.numeric(f)
  w<-as.numeric(d$W_FSTUWT)
  wmean<-function(x)sum(w*x)/sum(w)
  wsd<-function(x)sqrt(sum(w*(x-wmean(x))^2)/sum(w))
  qs<-function(x)s12_weighted_quantile(x,w,c(.1,.5,.9))
  pe<-qs(e);pf<-qs(f)
  data.frame(hypothesis_id=row$hypothesis_id,
             family_id=row$family_id,outcome=row$outcome,
             focal_variable=row$source_variable,
             continuous_source=TRUE,
             n=nrow(d),schools=length(unique(as.character(d$school_id))),
             ESCS_weighted_mean=wmean(e),ESCS_weighted_sd=wsd(e),
             ESCS_min=min(e),ESCS_max=max(e),ESCS_weighted_p10=pe[1],
             ESCS_weighted_p50=pe[2],ESCS_weighted_p90=pe[3],
             focal_weighted_mean=wmean(f),focal_weighted_sd=wsd(f),
             focal_min=min(f),focal_max=max(f),
             focal_weighted_p10=pf[1],focal_weighted_p50=pf[2],
             focal_weighted_p90=pf[3],
             unweighted_Pearson=unname(stats::cor(e,f,method='pearson')),
             unweighted_Spearman=unname(stats::cor(e,f,method='spearman')),
             final_weighted_Pearson=s12_weighted_cor(e,f,w),
             minimum_joint_cell_students=min(support$unweighted_students),
             minimum_joint_cell_schools=min(support$supporting_schools),
             schools_within_school_focal_variation=sum(vapply(
               split(f,as.character(d$school_id)),
               function(x)length(unique(x))>1L,logical(1))),
             focal_tertiles_distinct=all(support$focal_tertiles_distinct),
             support_diagnostic_not_positivity_proof=TRUE,
             interpretation='OBSERVATIONAL_CONDITIONAL_ASSOCIATION',
             stringsAsFactors=FALSE)
}

# Explicit negative-control fixture for inventory and grouping gates.
s12_validate_plan_integrity <- function(p) {
  if(!is.data.frame(p)||nrow(p)!=18L||anyDuplicated(p$hypothesis_id))return(FALSE)
  expected<-list(
    H1=c('stdv_work_for_pay','O1_out_of_school_core','ORIGINAL_G14_NINE'),
    H2=c('st_digital_learning_weekend_hours','O1_out_of_school_core','ORIGINAL_G14_NINE'),
    H4=c('icdv_ict_self_efficacy','C1_combined_ict_core','ORIGINAL_G14_NINE'),
    H3=c('st_total_homework_time_all_subjects','O1_out_of_school_core','HOMEWORK_THREE_UNADJUSTED'),
    H6=c('stdv_ict_resources','O1_out_of_school_core','ADDENDUM_G14A_SIX'),
    H7=c('icdv_ict_access_quality','I1_in_school_core','ADDENDUM_G14A_SIX'))
  for(h in names(expected)) {
    z<-p[p$decision==h,,drop=FALSE]
    if(nrow(z)!=3L ||
       !identical(sort(z$outcome),sort(c('MATH','READ','SCIE'))) ||
       length(unique(z$source_variable))!=1L ||
       length(unique(z$base_model))!=1L ||
       length(unique(z$multiplicity_family))!=1L ||
       !identical(c(z$source_variable[1],z$base_model[1],
                    z$multiplicity_family[1]),expected[[h]]))return(FALSE)
  }
  TRUE
}
s12_negative_control_fixtures <- function() {
  p<-s12_plan()
  bad_model<-p;bad_model$base_model[bad_model$decision=='H7']<-
    'O1_out_of_school_core'
  bad_family<-p;bad_family$multiplicity_family[bad_family$decision=='H6']<-
    'ORIGINAL_G14_NINE'
  bad_inventory<-p[-1,,drop=FALSE]
  # Weighted centring: using an uncentred product must be detected.
  x<-c(-2,-1,0,1,3);y<-c(1,3,2,4,6);w<-c(1,2,3,4,1)
  centered<-(x-sum(w*x)/sum(w))*(y-sum(w*y)/sum(w))
  wrong<-x*y
  # H6/H7 cannot silently shrink their base membership.
  base<-c(TRUE,TRUE,FALSE,TRUE);false_extra<-base & c(TRUE,FALSE,TRUE,TRUE)
  s12_validate_plan_integrity(p) &&
    !s12_validate_plan_integrity(bad_model) &&
    !s12_validate_plan_integrity(bad_family) &&
    !s12_validate_plan_integrity(bad_inventory) &&
    !isTRUE(all.equal(centered,wrong)) &&
    !identical(base,false_extra)
}

s12_preflight_model <- function(pack,row) {
  b<-s12_build(pack$loaded,pack$focals,row)
  s<-s12_rep_support(b$frame,b$pf1,pack$loaded$env08)
  cell<-s12_overlap(b,row)
  continuous<-s12_continuous_diagnostics(b,row,cell)
  info<-b$meta
  for(nm in names(s))info[[nm]]<-s[[nm]]
  info$small_ESCS_by_category_cells<-sum(cell$small_cell_n_under_30)
  info$blocking_low_support_cells<-sum(cell$blocking_low_support)
  info$min_ESCS_by_category_n<-min(cell$unweighted_students)
  info$min_ESCS_by_category_schools<-min(cell$supporting_schools)
  info$review_flag<-info$final_weight_retention<.90 ||
    info$weighted_predictor_condition>30 ||
    info$max_school_final_weight_share>.05 ||
    info$small_ESCS_by_category_cells>0
  info$estimation_feasibility_hold<-info$blocking_low_support_cells>0 ||
    info$weighted_predictor_condition>100
  info$conditional_percentiles_require_joint_support_review<-
    any(cell$small_cell_n_under_30) || any(!cell$focal_tertiles_distinct)
  # IDs are retained IN MEMORY only to verify cross-outcome membership;
  # the returned keys are never written to an output artifact.
  list(meta=info,map=b$map,support=cell,continuous=continuous,
       student_keys=as.character(b$frame$student_id),
       school_keys=as.character(b$frame$school_id))
}

# S5-style descriptive selection review, not inverse-probability correction.
# Every subgroup report must name its analytic baseline explicitly.
s12_selection <- function(pack,plan) {
  v<-pack$loaded$bundle$analysis_view
  n<-nrow(v);w<-as.numeric(v$W_FSTUWT)
  s12_abort(all(is.finite(w)&w>0),'Selection audit requires valid final weights.')
  get_selection<-function(nm) {
    # For school-enrolment STRATA, use original protected RDS counts.
    # The accepted analysis view may contain a log-transformed school-size
    # model predictor; applying thresholds 500/1500 to it is invalid.
    if(identical(nm,'scdv_school_size')) {
      s12_abort(nm %in% names(pack$focals$selection_columns),
                'S5 school enrolment needs the protected original-RDS count.')
      return(pack$focals$selection_columns[[nm]])
    }
    if(nm %in% names(v))return(v[[nm]])
    if(nm %in% names(pack$focals$selection_columns))
      return(pack$focals$selection_columns[[nm]])
    NULL
  }
  e<-as.numeric(v$stdv_escs_index)
  g<-get_selection('st_student_gender')
  s12_abort(!is.null(g),'GENDER missing from validated selection source.')
  g<-as.character(g);g[is.na(g)]<-'Gender missing'
  egr<-rep('ESCS missing',n)
  ok<-which(is.finite(e));rr<-rank(e[ok],ties.method='average')
  egr[ok]<-paste0('ESCS quintile ',pmin(5L,pmax(1L,ceiling(5*rr/length(ok)))))
  ict<-pack$focals$columns[['stdv_ict_resources']]
  s12_abort(is.numeric(ict)&&length(ict)==n,'Home ICT resource selection source missing.')
  ictgroup<-rep('Home ICT resources missing',n)
  obs<-which(is.finite(ict))
  iq<-s12_weighted_quantile(ict[obs],w[obs],c(1/3,2/3))
  if(diff(iq)>0)ictgroup[obs]<-as.character(cut(ict[obs],
                                                c(-Inf,iq,Inf),labels=c('Lower third','Middle third','Upper third'),
                                                include.lowest=TRUE))
  else ictgroup[obs]<-'Tertiles unavailable - tied thresholds'
  stype<-get_selection('scdv_school_type_public_private')
  ssize<-get_selection('scdv_school_size')
  s12_abort(!is.null(stype) && !is.null(ssize),
            'S5 school type/size selection strata unavailable; do not omit silently.')
  stype<-as.character(stype);stype[is.na(stype)]<-'School type missing'
  s12_abort(is.numeric(ssize) && length(ssize)==n &&
              all(ssize[is.finite(ssize)]>0) &&
              any(ssize>500,na.rm=TRUE) && any(ssize>1500,na.rm=TRUE),
            'School size selection must use native, positive, unlogged school enrolment counts.')
  # The original v2.4 school-size measure is school-level: students within
  # the same school must have consistent nonmissing source counts.
  same_school <- split(seq_len(n),as.character(v$school_id))
  s12_abort(all(vapply(same_school,function(ii)
    length(unique(ssize[ii][is.finite(ssize[ii])]))<=1L,logical(1))),
    'Native school enrolment values differ across students in one school.')
  ssize_group<-ifelse(!is.finite(ssize),'School size missing',
                      ifelse(ssize<=500,'Up to 500',ifelse(ssize<=1500,'501-1500','More than 1500')))
  groups<-list(ALL=rep('All',n),ESCS_quintile=egr,gender=g,
               home_ICT_resource_third=ictgroup,school_type=stype,
               school_enrolment=ssize_group)
  rows<-list()
  for(i in seq_len(nrow(plan))) {
    r<-plan[i,,drop=FALSE]
    parent<-pack$loaded$bundle$specifications$model_masks[[
      paste(r$base_model,r$outcome,sep='__')]]
    xx<-if(r$source_variable %in% names(v))v[[r$source_variable]] else
      pack$focals$columns[[r$source_variable]]
    selected<-parent & s12_valid(xx)
    s12_abort(length(parent)==n && all(!selected|parent),
              'Selection mask contradicts reference membership.')
    for(kind in names(groups))for(level in unique(groups[[kind]])) {
      ix<-groups[[kind]]==level & !is.na(groups[[kind]])
      base<-ix & parent;ret<-ix & selected
      denom<-sum(base)
      if(denom==0L)next
      count<-sum(ret);nb<-length(unique(as.character(v$school_id[base])))
      nr<-length(unique(as.character(v$school_id[ret])))
      suppressed<-denom<30L || nb<5L || (count>0L && (count<30L || nr<5L))
      rows[[length(rows)+1L]]<-data.frame(
        hypothesis_id=r$hypothesis_id,outcome=r$outcome,
        stratifier=kind,stratum=level,
        report_status=if(suppressed)'SUPPRESSED_SMALL_GROUP' else
          'DESCRIPTIVE_NOT_SELECTION_BIAS_CORRECTION',
        base_n=if(suppressed)NA_integer_ else denom,
        retained_n=if(suppressed)NA_integer_ else count,
        base_schools=if(suppressed)NA_integer_ else nb,
        retained_schools=if(suppressed)NA_integer_ else nr,
        unweighted_retention=if(suppressed)NA_real_ else count/denom,
        final_weight_retention=if(suppressed)NA_real_ else
          sum(w[ret])/sum(w[base]),
        baseline='VALIDATED_PARENT_MODEL_OUTCOME_SPECIFIC_ELIGIBLE_CASES',
        interpretation='DESCRIPTIVE_RETENTION_NOT_BIAS_DIRECTION_OR_CORRECTION',
        stringsAsFactors=FALSE)
    }
  }
  do.call(rbind,rows)
}

s12_review_template <- function(run,preflight_md5,h10,h11,register,
                                addendum_md5,flags,holds) {
  data.frame(
    approval_status='PENDING_SCRIPT12_V22_RESEARCHER_DECISION',
    approved_by='RESEARCHER_SIGNATURE_REQUIRED',approval_date='YYYY-MM-DD',
    preflight_run=run,preflight_handoff_md5=preflight_md5,
    protected_script10_handoff_md5=h10,
    protected_script11_handoff_md5=h11,
    protected_working_blocks_md5=register,
    protected_approved_G14A_addendum_md5=addendum_md5,
    reviewed_original_G14_priority_scope='REVIEW_REQUIRED_9_ORIGINAL_POST_PRIOR_ANALYSIS',
    reviewed_G14A_addendum_scope='REVIEW_REQUIRED_6_SUPPLEMENTARY_EXPLORATORY',
    reviewed_exact_18_model_plan='REVIEW_REQUIRED_18_MODEL_OUTCOMES_AND_PARENT_MODELS',
    reviewed_categorical_source_coding='REVIEW_REQUIRED_11_9_6_LEVELS_AND_REFERENCE',
    reviewed_H6_H7_original_continuous_indices='REVIEW_REQUIRED_ORIGINAL_INDICES_AND_CENTRES',
    reviewed_ESCS_focal_joint_support='REVIEW_REQUIRED_3X3_CELLS_SCHOOLS_KISH_AND_BOUNDARIES',
    reviewed_selection_and_S1_to_S5='REVIEW_REQUIRED_COMPLETE_CASE_AND_MEASUREMENT_LIMITS',
    reviewed_joint_inference_and_multiplicity='REVIEW_REQUIRED_9_BH_BY_6_BH_BY_15_BH_BY_3_UNADJUSTED',
    reviewed_source_provenance='REVIEW_REQUIRED_112_ANCHORS_CURRENT_RUNS_ADDENDUM_SHA256',
    researcher_review_flags_n=as.integer(flags),
    unfit_feasibility_holds_n=as.integer(holds),
    original_primary_reporting_policy='G14_NINE_BH_BY_POST_PRIOR_ANALYSIS_UNCHANGED',
    approved_addendum_reporting_policy='G14A_SIX_SUPPLEMENTARY_EXPLORATORY_BH_BY',
    combined_sensitivity_policy='JOINT_FIFTEEN_BH_BY_SENSITIVITY_ONLY',
    homework_reporting_policy='HOMEWORK_THREE_EXPLORATORY_UNADJUSTED',
    H5_HLM_deferred='SEPARATE_HLM_DESIGN_AND_WEIGHTING_APPROVAL_REQUIRED',
    later_gender_disposition='NOT_AUTHORISED_SEPARATE_PROTOCOL_REQUIRED',
    reviewer_rationale='REPLACE_WITH_SUBSTANTIVE_RESEARCHER_DECISION_200_CHARACTERS',
    stringsAsFactors=FALSE)
}
s12_read_policy <- function(path,run,preflight_hash,paths,flags,holds) {
  s12_abort(file.exists(path),'Researcher estimation approval CSV absent.')
  a<-utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
  cols<-names(s12_review_template(run,preflight_hash,
                                  s12_md5(paths[['Script10_handoff']]),s12_md5(paths[['Script11_handoff']]),
                                  s12_md5(paths[['Working_blocks_register']]),
                                  s12_md5(paths[['G14_approved_addendum']]),flags,holds))
  s12_abort(nrow(a)==1L && identical(names(a),cols),
            'Signed researcher approval must retain all v2.2.4 columns in order.')
  s12_abort(identical(a$approval_status,'APPROVED_FOR_SCRIPT12_V22_ESTIMATION') &&
              identical(a$preflight_run,run) &&
              identical(a$preflight_handoff_md5,preflight_hash) &&
              identical(a$protected_script10_handoff_md5,s12_md5(paths[['Script10_handoff']])) &&
              identical(a$protected_script11_handoff_md5,s12_md5(paths[['Script11_handoff']])) &&
              identical(a$protected_working_blocks_md5,s12_md5(paths[['Working_blocks_register']])) &&
              identical(a$protected_approved_G14A_addendum_md5,
                        s12_md5(paths[['G14_approved_addendum']])) &&
              identical(as.integer(a$researcher_review_flags_n),as.integer(flags)) &&
              identical(as.integer(a$unfit_feasibility_holds_n),as.integer(holds)) &&
              holds==0L,
            'Researcher approval/source locks differ or feasibility holds remain.')
  s12_abort(grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$',a$approval_date) &&
              !is.na(as.Date(a$approval_date)) &&
              nzchar(trimws(a$approved_by)) &&
              !grepl('REQUIRED|PENDING|REPLACE',a$approved_by,ignore.case=TRUE) &&
              nchar(trimws(a$reviewer_rationale))>=200L &&
              !grepl('REPLACE',a$reviewer_rationale,fixed=TRUE),
            'Approval name/date or substantive reviewer rationale incomplete.')
  expected<-c(
    reviewed_original_G14_priority_scope='REVIEWED_9_ORIGINAL_POST_PRIOR_ANALYSIS',
    reviewed_G14A_addendum_scope='REVIEWED_6_SUPPLEMENTARY_EXPLORATORY',
    reviewed_exact_18_model_plan='REVIEWED_18_MODEL_OUTCOMES_AND_PARENT_MODELS',
    reviewed_categorical_source_coding='REVIEWED_11_9_6_LEVELS_AND_REFERENCE',
    reviewed_H6_H7_original_continuous_indices='REVIEWED_ORIGINAL_INDICES_AND_CENTRES',
    reviewed_ESCS_focal_joint_support='REVIEWED_3X3_CELLS_SCHOOLS_KISH_AND_BOUNDARIES',
    reviewed_selection_and_S1_to_S5='REVIEWED_COMPLETE_CASE_AND_MEASUREMENT_LIMITS',
    reviewed_joint_inference_and_multiplicity='REVIEWED_9_BH_BY_6_BH_BY_15_BH_BY_3_UNADJUSTED',
    reviewed_source_provenance='REVIEWED_112_ANCHORS_CURRENT_RUNS_ADDENDUM_SHA256',
    original_primary_reporting_policy='G14_NINE_BH_BY_POST_PRIOR_ANALYSIS_UNCHANGED',
    approved_addendum_reporting_policy='G14A_SIX_SUPPLEMENTARY_EXPLORATORY_BH_BY',
    combined_sensitivity_policy='JOINT_FIFTEEN_BH_BY_SENSITIVITY_ONLY',
    homework_reporting_policy='HOMEWORK_THREE_EXPLORATORY_UNADJUSTED',
    H5_HLM_deferred='SEPARATE_HLM_DESIGN_AND_WEIGHTING_APPROVAL_REQUIRED',
    later_gender_disposition='NOT_AUTHORISED_SEPARATE_PROTOCOL_REQUIRED')
  s12_abort(all(vapply(names(expected),function(nm)
    identical(as.character(a[[nm]]),unname(expected[[nm]])),logical(1))),
    'Signed researcher policy changed approved G14/G14A boundaries.')
  a
}

s12_joint <- function(fit,terms,pack,df_complete=79) {
  s12_abort(length(terms)>0L &&
              all(terms %in% names(fit$pooled$beta)) && !anyDuplicated(terms),
            'Joint interaction restriction does not match fitted coefficients.')
  if(length(terms)==1L) {
    q<-pack$loaded$env08$stage2_p2_coefficient_inference(fit$pooled,df_complete)
    z<-q[match(terms,q$term),,drop=FALSE]
    s12_abort(nrow(z)==1L && is.finite(z$p_unadjusted),
              'Barnard–Rubin one-df interaction not estimable.')
    data.frame(test_type='BARNARD_RUBIN_t_1df',F_statistic=z$t^2,
               df1=1,df2=z$df,p_unadjusted=z$p_unadjusted,
               numerical_validation='SCRIPT08_10PV_FULL_COVARIANCE',stringsAsFactors=FALSE)
  } else {
    z<-pack$loaded$env09$s09_d1_from_per_pv(
      fit$manual,terms,df_complete=df_complete,crosscheck=TRUE)
    s12_abort(is.finite(z$p) && z$p>=0 && z$p<=1 &&
                as.integer(z$df1)==length(terms) &&
                is.finite(z$independent_max_abs_difference),
              'Joint multi-category D1/Reiter does not match independent mitml.')
    data.frame(test_type='D1_REITER_joint_F',F_statistic=z$F,
               df1=z$df1,df2=z$df2,p_unadjusted=z$p,
               numerical_validation='SCRIPT09_D1_AND_INDEPENDENT_MITML',stringsAsFactors=FALSE)
  }
}

# Conditional focal-category contrasts and continuous focal slopes at three
# weighted ESCS percentiles. All PV-specific estimates/covariances pooled anew;
# NOT simultaneous/multiplicity-adjusted or evidence of causal moderation.
s12_conditional <- function(fit,b,row,pack) {
  d<-b$frame;z<-d$stdv_escs_index;w<-d$W_FSTUWT
  q<-s12_weighted_quantile(z,w,c(.1,.5,.9))
  zbar<-sum(w*z)/sum(w)
  out<-list();cells<-s12_overlap(b,row)
  for(j in seq_len(nrow(b$map)))for(i in seq_along(q)) {
    nm<-b$map$focal_original_coefficients[[j]]
    term<-b$map$interaction_alias[[j]]
    s12_abort(all(c(nm,term) %in% names(fit$pooled$beta)),
              'Conditional contrast missing lower-order/interaction coefficient.')
    delta_escs<-unname(q[[i]]-zbar)
    estratum<-c('Lower','Middle','Upper')[[i]]
    sub<-cells[cells$ESCS_tertile==estratum,,drop=FALSE]
    if(is.factor(d[[b$analysis_focal]])) {
      wanted<-c(b$map$focal_category_vs_reference[[j]],
                b$map$factor_reference[[j]])
      sub<-sub[sub$focal_level %in% wanted,,drop=FALSE]
      supported<-nrow(sub)==2L && all(sub$unweighted_students>=30L) &&
        all(sub$supporting_schools>=5L)
    } else {
      supported<-nrow(sub)==3L && all(sub$unweighted_students>=30L) &&
        all(sub$supporting_schools>=5L) && all(sub$focal_tertiles_distinct)
    }
    if(!supported) {
      out[[length(out)+1L]]<-data.frame(
        hypothesis_id=row$hypothesis_id,outcome=row$outcome,
        focal_coefficient=nm,interaction_coefficient=term,
        focal_category=b$map$focal_category_vs_reference[[j]],
        ESCS_quantile=c('p10','p50','p90')[[i]],ESCS_value=q[[i]],
        ESCS_centre=zbar,estimate=NA_real_,se=NA_real_,
        ci_lower=NA_real_,ci_upper=NA_real_,
        conditional_support_status='SUPPRESSED_INSUFFICIENT_JOINT_SUPPORT',
        interpretation='NOT_A_SEPARATE_HYPOTHESIS_TEST_NONCAUSAL',
        stringsAsFactors=FALSE)
      next
    }
    per<-lapply(fit$manual,function(zpv) {
      u<-zpv$U
      beta<-unname(zpv$beta[[nm]]+delta_escs*zpv$beta[[term]])
      var<-unname(u[nm,nm]+2*delta_escs*u[nm,term]+delta_escs^2*u[term,term])
      s12_abort(is.finite(var) && var>0,
                'Invalid within-PV conditional-contrast variance.')
      list(beta=c(s12_conditional=beta),
           U=matrix(var,1L,1L,dimnames=list('s12_conditional','s12_conditional')))
    })
    pooled<-pack$loaded$env08$stage2_p2_pool_pvs(per)
    inf<-pack$loaded$env08$stage2_p2_coefficient_inference(pooled,79)
    # Conditional contrasts are descriptive only at supported observed ESCS
    # regions; support thresholds do not create a second testing family.
    out[[length(out)+1L]]<-data.frame(
      hypothesis_id=row$hypothesis_id,outcome=row$outcome,
      focal_coefficient=nm,interaction_coefficient=term,
      focal_category=b$map$focal_category_vs_reference[[j]],
      ESCS_quantile=c('p10','p50','p90')[[i]],ESCS_value=q[[i]],
      ESCS_centre=zbar,estimate=inf$estimate,se=inf$se,
      ci_lower=inf$ci_lower,ci_upper=inf$ci_upper,
      conditional_support_status='DESCRIPTIVE_SUPPORTED_REGION_NOT_CAUSAL',
      interpretation='EXPLORATORY_MARGINAL_NOT_SIMULTANEOUS_NONCAUSAL',
      stringsAsFactors=FALSE)
  }
  do.call(rbind,out)
}

# All three families are pre-declared and exhaustively reported. Validate the
# Script09 adjusted result against independent stats::p.adjust on the same list.
s12_adjust_family <- function(pack,tests,family_id,expected_n) {
  s12_abort(nrow(tests)==expected_n && !anyDuplicated(tests$hypothesis_id) &&
              all(is.finite(tests$p_unadjusted) & tests$p_unadjusted>=0 &
                    tests$p_unadjusted<=1),
            paste('Incomplete multiplicity family:',family_id))
  inv<-tests['hypothesis_id'];inv$family<-family_id
  a<-pack$loaded$env09$s09_adjust_complete_family(inv,
                                                  tests[c('hypothesis_id','p_unadjusted')], 'hypothesis_id',family_id)
  ix<-match(tests$hypothesis_id,a$hypothesis_id)
  s12_abort(!anyNA(ix) && nrow(a)==expected_n &&
              isTRUE(all.equal(as.numeric(a$p_BH[ix]),
                               as.numeric(stats::p.adjust(tests$p_unadjusted,'BH')),
                               tolerance=1e-12)) &&
              isTRUE(all.equal(as.numeric(a$p_BY[ix]),
                               as.numeric(stats::p.adjust(tests$p_unadjusted,'BY')),
                               tolerance=1e-12)),
            paste('Script09 and independent BH/BY disagree:',family_id))
  list(BH=a$p_BH[ix],BY=a$p_BY[ix])
}

s12_downstream_handoff <- function(catalogue,plan) {
  # Explicit *metadata only*: no student identifiers, school IDs, raw PVs,
  # individual predictions, residuals or design weights may leave memory.
  z<-merge(plan,catalogue[c('hypothesis_id','n_base','n_common','schools',
                            'final_weight_retention','full_sample_final_weight_retention',
                            'estimation_feasibility_hold','review_flag','ESCS_weighted_mean',
                            'focal_weighted_mean','interaction_df','reference_source_terms',
                            'reduced_source_terms','moderated_source_terms','reduced_model_status')],
           by='hypothesis_id',sort=FALSE)
  z<-z[match(plan$hypothesis_id,z$hypothesis_id),,drop=FALSE]
  s12_abort(nrow(z)==18L && identical(z$hypothesis_id,plan$hypothesis_id),
            'Downstream handoff does not reconcile all eighteen specifications.')
  z$uses_10PVs_and_Fay_BRR80<-TRUE
  z$inferential_interpretation<-'DESIGN_BASED_ADJUSTED_ASSOCIATIONS_NONCAUSAL'
  z$S1_to_S5_measurement_and_selection_limits_apply<-TRUE
  z$HLM_cross_level_source_not_A_FITTED_HLM_RESULT<-TRUE
  z$H5_and_gender_moderation_deferred<-TRUE
  z$cross_context_coefficient_comparisons_NOT_authorised<-TRUE
  z$seven_working_blocks_are_candidate_pool_not_18_test_inventory<-TRUE
  z$sample_membership_and_centres_must_be_revalidated_for_HLM<-TRUE
  z$not_permission_to_export_student_rows<-TRUE
  z
}

run_stage2_script12 <- function(mode=c('preflight','estimate'),
                                preflight_run=NULL,approval_csv=NULL,authorisation=NULL,
                                output_root='output/private/inferential_modeling/2022/design_based_ESCS_moderation',...) {
  mode<-match.arg(mode)
  s12_abort(length(list(...))==0L,'Unexpected Script12 arguments.')
  if(mode=='preflight') {
    s12_abort(is.null(preflight_run) && is.null(approval_csv) &&
                is.null(authorisation),
              'Preflight MUST NOT take estimation approval.')
  } else s12_abort(identical(authorisation,
                             'I_AUTHORISE_SCRIPT12_V22_18_DESIGN_BASED_MODERATION_FITS') &&
                     is.character(preflight_run) && length(preflight_run)==1L &&
                     !is.na(preflight_run) && dir.exists(preflight_run) &&
                     is.character(approval_csv) && length(approval_csv)==1L &&
                     file.exists(approval_csv),
                   'Estimation requires reviewed preflight, signed CSV and exact authorisation.')
  runs<-s12_runs();paths<-s12_paths(runs)
  if(mode=='estimate')paths<-c(paths,
                               Researcher_signed_policy=approval_csv,
                               Script12_preflight_handoff=file.path(preflight_run,
                                                                    '10_SCRIPT12_PREFLIGHT_HANDOFF_REVIEW_REQUIRED.rds'),
                               Script12_preflight_plan=file.path(preflight_run,
                                                                 '03_G14_G14A_FIXED_18_MODEL_OUTCOME_PLAN.csv'),
                               Script12_preflight_models=file.path(preflight_run,
                                                                   '04_ALL_18_MODERATION_PREFLIGHTS_NO_ESTIMATES.csv'),
                               Script12_preflight_support=file.path(preflight_run,
                                                                    '05_ESCS_BY_FOCAL_JOINT_SUPPORT_NO_ESTIMATES.csv'),
                               Script12_preflight_G14=file.path(preflight_run,
                                                                '06_ORIGINAL_G14_RESEARCHER_DECISION_CROSSWALK.csv'),
                               Script12_preflight_focals=file.path(preflight_run,
                                                                   '07_SIX_FOCAL_SOURCE_PROVENANCE.csv'),
                               Script12_preflight_dictionary=file.path(preflight_run,
                                                                       '08_EXACT_INTERACTION_TERM_DICTIONARY.csv'),
                               Script12_preflight_continuous=file.path(preflight_run,
                                                                       '26_CONTINUOUS_FOCAL_JOINT_SUPPORT_DIAGNOSTICS_NO_ESTIMATES.csv'),
                               Script12_preflight_addendum=file.path(preflight_run,
                                                                     '27_APPROVED_G14A_ADDENDUM_CROSSWALK_NO_ESTIMATES.csv'),
                               Script12_preflight_downstream=file.path(preflight_run,
                                                                       '28_STAGE2_DOWNSTREAM_MODERATION_HANDOFF_METADATA.csv'),
                               Script12_preflight_selection=file.path(preflight_run,
                                                                      '09_S5_DESCRIPTIVE_MODERATION_COMPLETE_CASE_SELECTION.csv'))
  s12_abort(all(file.exists(paths)),paste('Missing Script12 protected files:',
                                          paste(names(paths)[!file.exists(paths)],collapse=', ')))
  s12_abort(all(vapply(c('survey','mitools','mitml','digest'),
                       requireNamespace,logical(1),quietly=TRUE)),
            'Install/validate survey, mitools, mitml and digest in R before continuing.')
  start<-Sys.time()
  outdir<-file.path(output_root,paste0('run_',
                                       format(start,'%Y%m%d_%H%M%S'),'_pid',Sys.getpid()))
  s12_abort(!dir.exists(outdir) && dir.create(outdir,recursive=TRUE,
                                              showWarnings=FALSE),'Cannot create fresh Script12 run folder.')
  save_csv<-function(x,nm)utils::write.csv(x,file.path(outdir,nm),
                                           row.names=FALSE,na='')
  save_rds<-function(x,nm) {
    target<-file.path(outdir,nm)
    s12_abort(!file.exists(target),'Refusing to overwrite Script12 output.')
    temp<-tempfile('script12_',tmpdir=outdir,fileext='.tmp')
    on.exit(if(file.exists(temp))unlink(temp),add=TRUE)
    saveRDS(x,temp,version=3)
    s12_abort(file.rename(temp,target),'Atomic RDS output write failed.')
  }
  checks<-list();nflags<-NA_integer_;nholds<-NA_integer_
  err<-'';warn<-character();before<-NULL;respaths<-NULL
  pack<-NULL;plan<-NULL;catalogue<-NULL;termmap<-NULL;support<-NULL
  g14<-NULL;g14a<-NULL;selection<-NULL;progress<-NULL;policy<-NULL
  continuous_diag<-NULL;downstream<-NULL
  mods<-list();coeffs<-list();tests<-list();diags<-list();ccs<-list()
  pvdiags<-list();conditional<-list();pooled_models<-list()
  add_check<-function(name,ok,note='') {
    yes<-isTRUE(ok)
    checks[[length(checks)+1L]]<<-data.frame(check=name,
                                             status=if(yes)'PASS' else 'FAIL',note=as.character(note),
                                             stringsAsFactors=FALSE)
    if(!yes)stop(paste('SCRIPT12 CONTROLLED VALIDATION FAILURE:',name,note),call.=FALSE)
    invisible(TRUE)
  }
  good<-tryCatch(withCallingHandlers({
    before<-vapply(paths,s12_md5,character(1))
    respaths<-vapply(paths,normalizePath,character(1),
                     winslash='/',mustWork=TRUE)
    expected<-s12_expected_hashes()
    add_check('accepted_v24_current_source_and_handoff_MD5_exact',
              identical(unname(before[names(expected)]),unname(expected)),
              'Never substitute historical Script12 v2.0/v1.3 source pins.')
    add_check('saved_Script12_v22_parseable_source',
              file.info(paths[['Script12_source']])$size>25000L &&
                length(parse(file=paths[['Script12_source']]))>0L)
    add_check('artificial_interaction_and_source_preservation_fixture',
              s12_fake_fixture() && s12_source_equivalence_fixture() &&
                s12_model_frame_source_fixture() && s12_negative_control_fixtures() &&
                s12_hierarchy_fixture(),
              'Incorrect inventory, wrong parent, wrong family, extra filter and uncentred product rejected.')
    g14<-s12_read_G14(paths[['G14_specification_decisions']])
    add_check('original_G14_priority_approval_not_formulas_verified',nrow(g14)==1L,
              'Approval of candidate priorities does NOT automatically approve final moderation tests.')
    g14a<-s12_read_G14_addendum(paths[['G14_approved_addendum']])
    add_check('approved_append_only_G14A_document_SHA256_and_scope_verified',
              nrow(g14a)==1L && g14a$no_estimation_without_new_policy)
    plan<-s12_plan()
    add_check('six_G14_G14A_theory_led_families_18_outcomes',
              nrow(plan)==18L && s12_validate_plan_integrity(plan) &&
                identical(as.integer(table(factor(plan$multiplicity_family,
                                                  levels=c('ORIGINAL_G14_NINE','ADDENDUM_G14A_SIX',
                                                           'HOMEWORK_THREE_UNADJUSTED')))),c(9L,6L,3L)))
    imported<-s12_load(paths,runs)
    s12_validate_lineage(paths,runs,imported)
    add_check('Script08_09_10_11_current_v24_results_verified',TRUE,
              'Old 14 November handoffs, historical v2.1 data or earlier Script12 are forbidden.')
    focals<-s12_focal_sources(paths,imported$loaded,plan)
    add_check('112_anchor_exact_alignment_six_G14_G14A_source_variables',
              nrow(focals$provenance)==6L &&
                all(focals$provenance$verified_anchor_columns==112L) &&
                all(focals$provenance$source_values_not_modified))
    pack<-list(loaded=imported$loaded,env11=imported$env11,
               reference=imported$reference,focals=focals)
    audits<-lapply(seq_len(nrow(plan)),function(i) {
      b<-s12_preflight_model(pack,plan[i,,drop=FALSE])
      b
    })
    catalogue<-do.call(rbind,lapply(audits,`[[`,'meta'))
    termmap<-do.call(rbind,lapply(audits,`[[`,'map'))
    support<-do.call(rbind,lapply(audits,`[[`,'support'))
    rownames(catalogue)<-NULL;rownames(termmap)<-NULL
    rownames(support)<-NULL
    cont<-Filter(Negate(is.null),lapply(audits,`[[`,'continuous'))
    s12_abort(length(cont)==9L,
              'Exactly 9 numeric-focal tests (H4/H6/H7 across outcomes) required.')
    continuous_diag<-do.call(rbind,cont)
    rownames(continuous_diag)<-NULL
    nflags<-as.integer(sum(catalogue$review_flag))
    nholds<-as.integer(sum(catalogue$estimation_feasibility_hold))
    add_check('18_hierarchical_models_all_80_BRR_replicates_full_rank',
              nrow(catalogue)==18L && all(catalogue$min_replicate_rank==catalogue$full_p) &&
                all(catalogue$replicate_rank_failures==0L) &&
                all(catalogue$min_positive_replicate_schools>=100L) &&
                all(catalogue$exact_nested_reduced_and_full))
    add_check('18_interaction_alias_inventory_exact_and_no_missing',
              nrow(termmap)==sum(catalogue$interaction_df) &&
                all(plan$hypothesis_id %in% catalogue$hypothesis_id) &&
                !anyDuplicated(termmap[c('hypothesis_id','interaction_alias')]))
    add_check('categorical_and_3x3_continuous_ESCS_overlap_not_silently_dropped',
              nrow(support)>0L && all(is.finite(support$final_weight_mass)) &&
                all(support$unweighted_students>=0L) &&
                all(catalogue$blocking_low_support_cells>=0L),
              paste(nflags,'review flags;',nholds,'feasibility holds.'))
    add_check('G14A_H6_H7_unmodified_O1_I1_parent_membership',
              all(catalogue$n_base[catalogue$decision=='H6']==7600L) &&
                all(catalogue$n_base[catalogue$decision=='H7']==7623L) &&
                all(catalogue$n_common[catalogue$decision %in% c('H6','H7')]==
                      catalogue$n_base[catalogue$decision %in% c('H6','H7')]) &&
                all(catalogue$schools[catalogue$decision %in% c('H6','H7')]==275L) &&
                all(catalogue$model_comparison_parent_sample_unchanged[
                  catalogue$decision %in% c('H6','H7')]),
              'Accepted Script10 O1=7600/I1=7623 with 275 schools each; verify exact current handoff.')
    add_check('nine_continuous_focal_joint_distribution_diagnostics',
              nrow(continuous_diag)==9L &&
                all(is.finite(continuous_diag$final_weighted_Pearson)) &&
                all(is.finite(continuous_diag$unweighted_Spearman)) &&
                all(catalogue$interaction_df[catalogue$decision %in% c('H6','H7')]==1L))
    # Equal n and equal school counts DO NOT prove equal student membership.
    # Compare every ordered student and school ID in memory across domains.
    family_membership<-vapply(unique(plan$family_id),function(f) {
      z<-audits[which(plan$family_id==f)]
      length(z)==3L && all(vapply(z[-1L],function(x)
        identical(z[[1L]]$student_keys,x$student_keys) &&
          identical(z[[1L]]$school_keys,x$school_keys),logical(1)))
    },logical(1))
    catalogue$same_membership_across_three_outcomes <-
      unname(family_membership[match(catalogue$family_id,
                                     names(family_membership))])
    add_check('all_model_outcomes_use_exact_same_IDs_within_family',
              all(family_membership) &&
                all(catalogue$same_membership_across_three_outcomes))
    selection<-s12_selection(pack,plan)
    add_check('G12_S5_ESCS_gender_home_ICT_school_context_selection_exported',
              nrow(selection)>0L &&
                setequal(unique(selection$stratifier),c('ALL','ESCS_quintile','gender',
                                                        'home_ICT_resource_third','school_type','school_enrolment')) &&
                all(is.finite(selection$final_weight_retention[
                  !is.na(selection$final_weight_retention)])))
    school_bands <- unique(selection$stratum[
      selection$stratifier=='school_enrolment'])
    add_check('S5_native_school_enrolment_bands_preserved',
              'Up to 500' %in% school_bands &&
                any(c('501-1500','More than 1500') %in% school_bands),
              paste('Observed school-enrolment bands:',paste(school_bands,collapse=' | ')))
    downstream<-s12_downstream_handoff(catalogue,plan)
    add_check('18_model_downstream_HLM_context_metadata_only',
              nrow(downstream)==18L &&
                all(downstream$HLM_cross_level_source_not_A_FITTED_HLM_RESULT))
    progress<-plan[c('hypothesis_id','family_id','outcome','family_role')]
    progress$status<-'PREFLIGHT_ONLY_NOT_ESTIMATED'
    if(mode=='estimate') {
      prior<-readRDS(paths[['Script12_preflight_handoff']])
      add_check('accepted_Script12_preflight_exact_source_MD5_and_version',
                identical(prior$version,'script12_v2_2_4') &&
                  identical(prior$status,'PASS_SCRIPT12_PREFLIGHT_REVIEW_REQUIRED_NO_ESTIMATES') &&
                  identical(prior$run_dir,preflight_run) &&
                  identical(prior$models_estimated,FALSE) &&
                  identical(prior$source_MD5,as.list(before[names(prior$source_MD5)])) &&
                  identical(prior$plan_md5,s12_md5(paths[['Script12_preflight_plan']])) &&
                  identical(prior$models_md5,s12_md5(paths[['Script12_preflight_models']])) &&
                  identical(prior$support_md5,s12_md5(paths[['Script12_preflight_support']])) &&
                  identical(prior$g14_md5,s12_md5(paths[['Script12_preflight_G14']])) &&
                  identical(prior$dictionary_md5,s12_md5(paths[['Script12_preflight_dictionary']])) &&
                  identical(prior$focals_md5,s12_md5(paths[['Script12_preflight_focals']])) &&
                  identical(prior$continuous_md5,s12_md5(paths[['Script12_preflight_continuous']])) &&
                  identical(prior$addendum_scope_md5,s12_md5(paths[['Script12_preflight_addendum']])) &&
                  identical(prior$downstream_md5,s12_md5(paths[['Script12_preflight_downstream']])) &&
                  identical(prior$selection_md5,s12_md5(paths[['Script12_preflight_selection']])) &&
                  identical(prior$approved_G14A_sha256,g14a$sha256) &&
                  identical(prior$n_review_flags,nflags) &&
                  identical(prior$n_feasibility_holds,nholds))
      add_check('no_moderation_feasibility_holds_before_estimation',nholds==0L,
                'Sparse categorical or conditioning failure must be redesigned before fitting.')
      policy<-s12_read_policy(approval_csv,preflight_run,
                              s12_md5(paths[['Script12_preflight_handoff']]),paths,nflags,nholds)
      add_check('independently_signed_source_bound_researcher_policy',nrow(policy)==1L)
      # Make an INCOMPLETE checkpoint directory. No output becomes accepted
      # unless all 36 fits and the final source-bound handoff pass.
      partial<-file.path(outdir,'checkpoints_INCOMPLETE_UNLESS_WHOLE_RUN_PASSES')
      s12_abort(dir.create(partial,showWarnings=FALSE),
                'Cannot create aggregate-only incomplete checkpoint folder.')
      write_checkpoint<-function(i,side,fit) {
        b<-list(status='INCOMPLETE_UNLESS_WHOLE_SCRIPT12_PASS',
                hypothesis_id=plan$hypothesis_id[[i]],comparison_side=side,
                per_pv=lapply(fit$manual,function(z)list(beta=z$beta,U=z$U)),
                pooled=fit$pooled,contains_student_rows=FALSE)
        temp<-tempfile('s12_',tmpdir=partial)
        on.exit(if(file.exists(temp))unlink(temp),add=TRUE)
        saveRDS(b,temp,version=3)
        target<-file.path(partial,sprintf('%02d_%s_%s.rds',i,
                                          plan$hypothesis_id[[i]],side))
        s12_abort(!file.exists(target) && file.rename(temp,target),
                  'Cannot save aggregate checkpoint atomically.')
      }
      for(i in seq_len(nrow(plan))) {
        row<-plan[i,,drop=FALSE];b<-s12_build(pack$loaded,pack$focals,row)
        dom<-as.character(row$outcome)
        fit0<-pack$loaded$env08$stage2_p2_fit_ten_pvs(
          b$frame,b$base_terms,dom,purpose='substantive',
          substantive_authorised=TRUE,independently_crosscheck=TRUE)
        d0<-pack$env11$s11_fit_diagnostics(fit0,b$frame,
                                           pack$loaded,row$hypothesis_id,dom,'S12_reduced')
        write_checkpoint(i,'reduced',fit0)
        fit1<-pack$loaded$env08$stage2_p2_fit_ten_pvs(
          b$frame,b$full_terms,dom,purpose='substantive',
          substantive_authorised=TRUE,independently_crosscheck=TRUE)
        d1<-pack$env11$s11_fit_diagnostics(fit1,b$frame,
                                           pack$loaded,row$hypothesis_id,dom,'S12_moderated')
        write_checkpoint(i,'moderated',fit1)
        s12_abort(nrow(fit0$comparisons)==10L && nrow(fit1$comparisons)==10L &&
                    all(fit0$comparisons$beta_match & fit0$comparisons$full_covariance_match) &&
                    all(fit1$comparisons$beta_match & fit1$comparisons$full_covariance_match),
                  'One or more per-PV coefficients or full covariances are inconsistent.')
        tests0<-s12_joint(fit1,b$interactions,pack,79)
        tests_res<-s12_joint(fit1,b$interactions,pack,
                             79-(ncol(b$pf1$x)-1L))
        z<-data.frame(hypothesis_id=row$hypothesis_id,
                      family_id=row$family_id,outcome=dom,decision=row$decision,
                      family_role=row$family_role,multiplicity_family=row$multiplicity_family,
                      source_variable=row$source_variable,
                      base_model=row$base_model,common_sample_n=nrow(b$frame),
                      restriction_terms=length(b$interactions),
                      restriction_names=paste(b$interactions,collapse=' | '),
                      tests0,p_residual_df_sensitivity=tests_res$p_unadjusted,
                      p_large_sample_sensitivity=if(length(b$interactions)==1L)
                        s12_joint(fit1,b$interactions,pack,Inf)$p_unadjusted else NA_real_,
                      interpretation='WHOLE_INTERACTION_JOINT_TEST_NOT_CAUSAL',
                      stringsAsFactors=FALSE)
        tests[[i]]<-z
        cf<-pack$env11$s11_secondary_coefficients(
          fit1,pack$loaded,row$hypothesis_id,dom,'S12_POST_PRIOR_ANALYSIS')
        cf$is_interaction<-cf$term %in% b$interactions
        cf$family_id<-row$family_id
        cf$family_role<-row$family_role
        cf$multiplicity_family<-row$multiplicity_family
        coeffs[[i]]<-cf
        pd0<-d0$per_pv;pd1<-d1$per_pv
        pd0$comparison_side<-'reduced';pd1$comparison_side<-'moderated'
        pvdiags[[i]]<-rbind(pd0,pd1)
        dg0<-d0$summary;dg1<-d1$summary
        dg0$comparison_side<-'reduced';dg1$comparison_side<-'moderated'
        diags[[i]]<-rbind(dg0,dg1)
        cc0<-d0$crosschecks;cc1<-d1$crosschecks
        cc0$comparison_side<-'reduced';cc1$comparison_side<-'moderated'
        ccs[[i]]<-rbind(cc0,cc1)
        conditional[[i]]<-s12_conditional(fit1,b,row,pack)
        pooled_models[[row$hypothesis_id]]<-list(
          hypothesis_id=row$hypothesis_id,outcome=dom,
          per_pv_reduced=lapply(fit0$manual,function(z)list(beta=z$beta,U=z$U)),
          pooled_reduced=fit0$pooled,
          per_pv_moderated=lapply(fit1$manual,function(z)list(beta=z$beta,U=z$U)),
          pooled_moderated=fit1$pooled,contains_student_rows=FALSE)
        progress$status[[i]]<-'REDUCED_AND_MODERATED_10PV_BRR80_CROSSCHECKED'
        cat(sprintf('Script 12 G14/G14A: %s / %s (%d of 18), two fits verified\n',
                    row$family_id,dom,i))
        rm(b,fit0,fit1,d0,d1)
      }
      fulltests<-do.call(rbind,tests)
      priority<-fulltests[fulltests$multiplicity_family=='ORIGINAL_G14_NINE',,
                          drop=FALSE]
      supplement<-fulltests[fulltests$multiplicity_family=='ADDENDUM_G14A_SIX',,
                            drop=FALSE]
      exploratory<-fulltests[fulltests$multiplicity_family=='HOMEWORK_THREE_UNADJUSTED',,
                             drop=FALSE]
      add_check('nine_plus_six_plus_three_complete_joint_test_families',
                nrow(priority)==9L && nrow(supplement)==6L &&
                  nrow(exploratory)==3L && nrow(fulltests)==18L &&
                  setequal(fulltests$hypothesis_id,plan$hypothesis_id) &&
                  all(is.finite(fulltests$p_unadjusted)))
      original_adj<-s12_adjust_family(pack,priority,
                                      'SCRIPT12_G14_ORIGINAL_NINE_POST_PRIOR_ANALYSIS',9L)
      priority$p_BH<-original_adj$BH;priority$p_BY<-original_adj$BY
      addendum_adj<-s12_adjust_family(pack,supplement,
                                      'SCRIPT12_G14A_SUPPLEMENTARY_SIX_POST_RESULTS',6L)
      supplement$p_BH<-addendum_adj$BH;supplement$p_BY<-addendum_adj$BY
      combined<-rbind(priority,supplement)
      fifteen_adj<-s12_adjust_family(pack,combined,
                                     'SCRIPT12_G14_PLUS_G14A_FIFTEEN_SENSITIVITY_ONLY',15L)
      combined$p_BH_15_sensitivity<-fifteen_adj$BH
      combined$p_BY_15_sensitivity<-fifteen_adj$BY
      combined$interpretation<-paste0(combined$interpretation,
                                      '_FIFTEEN_TEST_SENSITIVITY_NOT_NEW_CONFIRMATION')
      priority$BH_q005<-priority$p_BH<=.05;priority$BY_q005<-priority$p_BY<=.05
      supplement$BH_q005<-supplement$p_BH<=.05
      supplement$BY_q005<-supplement$p_BY<=.05
      exploratory$p_BH<-NA_real_;exploratory$p_BY<-NA_real_
      fulltests$p_BH_within_family<-NA_real_
      fulltests$p_BY_within_family<-NA_real_
      fulltests$p_BH_15_sensitivity<-NA_real_
      fulltests$p_BY_15_sensitivity<-NA_real_
      ixp<-match(priority$hypothesis_id,fulltests$hypothesis_id)
      ixs<-match(supplement$hypothesis_id,fulltests$hypothesis_id)
      ix15<-match(combined$hypothesis_id,fulltests$hypothesis_id)
      fulltests$p_BH_within_family[ixp]<-priority$p_BH
      fulltests$p_BY_within_family[ixp]<-priority$p_BY
      fulltests$p_BH_within_family[ixs]<-supplement$p_BH
      fulltests$p_BY_within_family[ixs]<-supplement$p_BY
      fulltests$p_BH_15_sensitivity[ix15]<-combined$p_BH_15_sensitivity
      fulltests$p_BY_15_sensitivity[ix15]<-combined$p_BY_15_sensitivity
      merged_diag<-do.call(rbind,diags)
      merged_cc<-do.call(rbind,ccs)
      merged_pv<-do.call(rbind,pvdiags)
      add_check('36_fits_360_PV_full_covariance_crosschecks_complete',
                length(pooled_models)==18L && nrow(merged_diag)==36L &&
                  nrow(merged_cc)==360L && nrow(merged_pv)==360L &&
                  all(merged_cc$beta_match & merged_cc$full_covariance_match &
                        merged_cc$coefficient_names_identical) &&
                  all(progress$status=='REDUCED_AND_MODERATED_10PV_BRR80_CROSSCHECKED') &&
                  length(list.files(partial,pattern='\\.rds$'))==36L)
      add_check('separate_G14_9_G14A_6_15_sensitivity_homework_3',
                nrow(combined)==15L &&
                  all(is.finite(priority$p_BH)&is.finite(priority$p_BY)) &&
                  all(is.finite(supplement$p_BH)&is.finite(supplement$p_BY)) &&
                  all(is.finite(combined$p_BH_15_sensitivity) &
                        is.finite(combined$p_BY_15_sensitivity)) &&
                  all(priority$p_BY>=priority$p_BH-1e-12) &&
                  all(supplement$p_BY>=supplement$p_BH-1e-12) &&
                  all(is.na(exploratory$p_BH)))
      multiplicity_accounting<-data.frame(
        family=c('ORIGINAL_G14_NINE','ADDENDUM_G14A_SIX',
                 'COMBINED_G14_G14A_FIFTEEN_SENSITIVITY',
                 'HOMEWORK_THREE_EXPLORATORY'),
        n_tests=c(9L,6L,15L,3L),
        methods=c('BH/BY','BH/BY','BH/BY','UNADJUSTED_ONLY'),
        status=c('ORIGINAL_POST_PRIOR_ANALYSIS_PRIORITY',
                 'SEPARATELY_APPROVED_POST_RESULTS_EXPLORATORY',
                 'SENSITIVITY_ONLY_NOT_NEW_CONFIRMATION',
                 'SECONDARY_EXPLORATORY_DESCRIPTIVE'),
        includes_prior_results=TRUE,stringsAsFactors=FALSE)
      
      save_csv(do.call(rbind,coeffs),
               '12_MODERATED_POOLED_COEFFICIENTS_EXPLORATORY.csv')
      save_csv(fulltests,'13_ALL_18_JOINT_INTERACTION_TESTS.csv')
      save_csv(priority,'14_NINE_G14_PRIORITY_OMNIBUS_BH_BY_POST_PRIOR_ANALYSIS.csv')
      save_csv(supplement,'29_SIX_G14A_SUPPLEMENTARY_EXPLORATORY_BH_BY.csv')
      save_csv(combined,'30_FIFTEEN_TEST_COMBINED_BH_BY_SENSITIVITY_ONLY.csv')
      save_csv(multiplicity_accounting,'31_MULTIPLICITY_FAMILY_ACCOUNTING.csv')
      save_csv(exploratory,'15_THREE_HOMEWORK_EXPLORATORY_UNADJUSTED.csv')
      save_csv(merged_diag,'16_REDUCED_AND_MODERATED_MODEL_DIAGNOSTICS.csv')
      save_csv(merged_cc,'17_ALL_360_INDEPENDENT_PV_COVARIANCE_CROSSCHECKS.csv')
      save_csv(merged_pv,'18_ALL_360_PV_DESCRIPTIVE_DIAGNOSTICS.csv')
      save_csv(do.call(rbind,conditional),
               '19_ESCS_PERCENTILE_CONDITIONAL_CONTRASTS_EXPLORATORY.csv')
      save_rds(pooled_models,'20_POOLED_REDUCED_AND_MODERATED_AGGREGATES_ONLY.rds')
      save_csv(policy,'21_SIGNED_RESEARCHER_POLICY_READ_ONLY_COPY.csv')
    }
    TRUE
  },warning=function(w) {
    warn<<-c(warn,conditionMessage(w));invokeRestart('muffleWarning')
  }),error=function(e) {err<<-conditionMessage(e);FALSE})
  after<-vapply(paths,function(p)if(file.exists(p))s12_md5(p) else NA_character_,
                character(1))
  resafter<-vapply(paths,function(p)if(file.exists(p))
    normalizePath(p,winslash='/',mustWork=TRUE) else NA_character_,character(1))
  unchanged<-if(!is.null(before))!is.na(after)&before==after&
    respaths==resafter else rep(FALSE,length(paths))
  if(!all(unchanged))good<-FALSE
  if(length(warn))good<-FALSE
  mf<-data.frame(role=names(paths),path=unname(paths),
                 resolved_before=if(is.null(respaths))rep('',length(paths)) else unname(respaths),
                 resolved_after=unname(resafter),
                 md5_before=if(is.null(before))rep('',length(paths)) else unname(before),
                 md5_after=unname(after),unchanged=unname(unchanged),stringsAsFactors=FALSE)
  save_csv(mf,'02_PROTECTED_SOURCE_MANIFEST.csv')
  if(!good)checks[[length(checks)+1L]]<-data.frame(check='FINAL_FAILURE',
                                                   status='FAIL',note=paste(c(err,warn,
                                                                              if(!all(unchanged))'PROTECTED_SOURCE_CHANGED'),collapse=' | '),
                                                   stringsAsFactors=FALSE)
  checktable<-do.call(rbind,checks)
  save_csv(checktable,'01_SCRIPT12_IMPLEMENTATION_CHECKS.csv')
  if(!is.null(plan))save_csv(plan,'03_G14_G14A_FIXED_18_MODEL_OUTCOME_PLAN.csv')
  if(!is.null(catalogue))save_csv(catalogue,
                                  '04_ALL_18_MODERATION_PREFLIGHTS_NO_ESTIMATES.csv')
  if(!is.null(support))save_csv(support,
                                '05_ESCS_BY_FOCAL_JOINT_SUPPORT_NO_ESTIMATES.csv')
  if(!is.null(g14))save_csv(g14,
                            '06_ORIGINAL_G14_RESEARCHER_DECISION_CROSSWALK.csv')
  if(!is.null(pack))save_csv(pack$focals$provenance,
                             '07_SIX_FOCAL_SOURCE_PROVENANCE.csv')
  if(!is.null(termmap))save_csv(termmap,
                                '08_EXACT_INTERACTION_TERM_DICTIONARY.csv')
  if(!is.null(selection))save_csv(selection,
                                  '09_S5_DESCRIPTIVE_MODERATION_COMPLETE_CASE_SELECTION.csv')
  if(!is.null(continuous_diag))save_csv(continuous_diag,
                                        '26_CONTINUOUS_FOCAL_JOINT_SUPPORT_DIAGNOSTICS_NO_ESTIMATES.csv')
  if(!is.null(g14a))save_csv(g14a,
                             '27_APPROVED_G14A_ADDENDUM_CROSSWALK_NO_ESTIMATES.csv')
  if(!is.null(downstream))save_csv(downstream,
                                   '28_STAGE2_DOWNSTREAM_MODERATION_HANDOFF_METADATA.csv')
  if(!is.null(progress))save_csv(progress,
                                 '23_MODERATION_FIT_PROGRESS.csv')
  status<-if(!good)'FAIL_OR_INCOMPLETE_NOT_FOR_INTERPRETATION' else
    if(mode=='preflight')'PASS_SCRIPT12_PREFLIGHT_REVIEW_REQUIRED_NO_ESTIMATES'
  else 'PASS_SCRIPT12_ESTIMATION_CROSSCHECKED_RESEARCHER_REVIEW_PENDING'
  if(good) {
    handoff<-list(version='script12_v2_2_4',status=status,mode=mode,
                  run_dir=outdir,
                  source_MD5=as.list(before),
                  plan_md5=s12_md5(file.path(outdir,'03_G14_G14A_FIXED_18_MODEL_OUTCOME_PLAN.csv')),
                  models_md5=s12_md5(file.path(outdir,'04_ALL_18_MODERATION_PREFLIGHTS_NO_ESTIMATES.csv')),
                  support_md5=s12_md5(file.path(outdir,'05_ESCS_BY_FOCAL_JOINT_SUPPORT_NO_ESTIMATES.csv')),
                  g14_md5=s12_md5(file.path(outdir,'06_ORIGINAL_G14_RESEARCHER_DECISION_CROSSWALK.csv')),
                  focals_md5=s12_md5(file.path(outdir,'07_SIX_FOCAL_SOURCE_PROVENANCE.csv')),
                  continuous_md5=s12_md5(file.path(outdir,
                                                   '26_CONTINUOUS_FOCAL_JOINT_SUPPORT_DIAGNOSTICS_NO_ESTIMATES.csv')),
                  addendum_scope_md5=s12_md5(file.path(outdir,
                                                       '27_APPROVED_G14A_ADDENDUM_CROSSWALK_NO_ESTIMATES.csv')),
                  downstream_md5=s12_md5(file.path(outdir,
                                                   '28_STAGE2_DOWNSTREAM_MODERATION_HANDOFF_METADATA.csv')),
                  selection_md5=s12_md5(file.path(outdir,
                                                  '09_S5_DESCRIPTIVE_MODERATION_COMPLETE_CASE_SELECTION.csv')),
                  approved_G14A_sha256=g14a$sha256,
                  dictionary_md5=s12_md5(file.path(outdir,'08_EXACT_INTERACTION_TERM_DICTIONARY.csv')),
                  n_review_flags=as.integer(nflags),
                  n_feasibility_holds=as.integer(nholds),
                  moderation_families=6L,
                  priority_G14_tests=9L,
                  approved_supplementary_G14A_tests=6L,
                  pooled_fifteen_test_sensitivity=15L,
                  exploratory_homework_tests=3L,
                  models_estimated=identical(mode,'estimate'),
                  all_18_models_preflighted=TRUE,
                  approval_addendum_only_authorises_preflight=TRUE,
                  individual_fits=if(mode=='estimate')36L else 0L,
                  PV_full_covariance_crosschecks=if(mode=='estimate')360L else 0L,
                  preflight_run=preflight_run,
                  signed_researcher_policy_MD5=if(mode=='estimate')s12_md5(approval_csv)
                  else NA_character_,
                  publication_ready=FALSE,
                  prior_results_are_NOT_independent_confirmation=TRUE,
                  original_Script10_48_and_9_families_unchanged=TRUE,
                  original_Script11_secondary_estimates_unchanged=TRUE,
                  approved_addendum_is_post_results_exploratory=TRUE,
                  combined_fifteen_sensitivity_not_confirmation=TRUE,
                  student_level_records_exported=FALSE,
                  HLM_ICC_and_cross_level_moderation_authorised=FALSE,
                  survey_design='TEN_PVS_W_FSTUWT_BRR80_FAY_RHO_0.5_MSE_TRUE',
                  moderation_tests='D1_REITER_JOINT_FOR_MULTI_DF_OR_BARNARD_RUBIN_FOR_1_DF',
                  interpretive_scope='OBSERVATIONAL_ADJUSTED_ASSOCIATION_NOT_CAUSAL')
    nm<-if(mode=='preflight')
      '10_SCRIPT12_PREFLIGHT_HANDOFF_REVIEW_REQUIRED.rds' else
        '22_SCRIPT12_ESTIMATION_HANDOFF_REVIEW_PENDING.rds'
    save_rds(handoff,nm)
    reread<-readRDS(file.path(outdir,nm))
    s12_abort(identical(reread$version,'script12_v2_2_4') &&
                identical(reread$status,status) &&
                identical(reread$source_MD5,as.list(before)) &&
                identical(reread$publication_ready,FALSE),
              'Script12 final handoff readback differs from protected sources.')
    if(mode=='preflight') {
      template<-s12_review_template(outdir,s12_md5(file.path(outdir,nm)),
                                    s12_md5(paths[['Script10_handoff']]),
                                    s12_md5(paths[['Script11_handoff']]),
                                    s12_md5(paths[['Working_blocks_register']]),
                                    s12_md5(paths[['G14_approved_addendum']]),nflags,nholds)
      save_csv(template,'11_SCRIPT12_RESEARCHER_POLICY_TEMPLATE_EDIT_COPY.csv')
    }
  }
  writeLines(capture.output(utils::sessionInfo()),
             file.path(outdir,'24_R_SESSION_INFO.txt'))
  notes<-c('PISA 2022 THAILAND — STAGE 2 SCRIPT 12 v2.2.4',
           paste('MODE:',mode),paste('STATUS:',status),paste('OUTPUT:',outdir),
           paste('PASS:',sum(checktable$status=='PASS'),
                 'FAIL:',sum(checktable$status=='FAIL')),
           paste('G14 outcome-specific model preflights:',
                 if(is.null(catalogue))0L else nrow(catalogue),'of 18'),
           paste('Preflight review flags:',nflags),
           paste('Feasibility holds requiring redesigned/justified scope:',nholds),
           paste('Reduced + moderated model fits:',if(good&&mode=='estimate')36L else 0L,
                 'of 36'),
           paste('PV full covariance crosschecks:',if(good&&mode=='estimate')360L else 0L,
                 'of 360'),
           'G14 9 priorities + G14A 6 post-results exploratory + H3 3 descriptive.',
           'BH/BY: 9 and 6 separately; 15 combined sensitivity; H3 unadjusted.',
           'G14/G14A NOT preregistered or independent confirmation.',
           'Source analysis view, corrected RDS and original results unchanged.',
           'No HLM/ICC/cross-level fitting, no causal conclusions, no new primary Script10 family.',
           'NO STUDENT IDs/rows, original PV observations or residuals exported.',
           'All results researcher-review-gated; not publication-ready.',
           paste('WARNINGS:',length(warn)),
           if(nzchar(err))paste('ERROR:',err) else 'ERROR: none')
  writeLines(notes,file.path(outdir,'25_RUN_SUMMARY_AND_LIMITS.txt'))
  cat(paste(notes,collapse='\n'),'\n')
  if(!good)stop('SCRIPT12 STOPPED; inspect failed output: ',outdir,call.=FALSE)
  invisible(list(status=status,mode=mode,output_dir=outdir,
                 checks=checktable,preflight=catalogue,
                 review_flags_n=nflags,feasibility_holds_n=nholds))
}

# Deliberately no execution on source. PRE-FLIGHT FIRST and researcher review.
