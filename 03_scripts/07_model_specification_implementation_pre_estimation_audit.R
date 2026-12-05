# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 07 (v1.2; 15 November 2026)
# APPROVED MODEL SPECIFICATION, CODING AND PRE-ESTIMATION AUDIT
# =============================================================================
# Purpose: Implement the researcher-approved G01–G16 handoff from Script 06.
# Read-only inputs; no fitted achievement models; no inference, imputation,
# model selection, source modifications, recoding of the accepted RDS, or
# population estimates. All CSV/RDS outputs live in a UNIQUE run directory.
#
# Inputs: accepted Stage 2 v2.1 RDS; current approved decision/candidate/pair/
# version/mapping metadata; ACCEPTED Script 06 v1.6.1 archive; separately verified
# G04 benchmark results. Source variables/terms come from the archived
# scenario-membership table; G01–G16 decisions GOVERN roles and transformations.
# The Script 06 v1.6.1 mapping is CURRENT; no backward dependency on the
# superseded Script 06 v1.5 mapping or pre-Script-05 screening archive.
#
# Primary B1, I1, O1, C1 are distinct model specifications. C1 is NOT the
# complete union of I1+O1. New U1 is that union, for common-sample nested
# comparisons ONLY. HLM and moderation are PLANNING items, not executable
# inferential models here. A1/grade stays held. Mathematical results are NOT
# generated; no regression is authorised by completing this script.
#
# Run from the project root:
#   source('scripts/.../07_model_specification_implementation_pre_estimation_audit.R')
# Or set RUN_SCRIPT07_AUTOMATICALLY <- FALSE before sourcing, then call
#   run_stage2_script07()
# =============================================================================

# Audit source-coded skips WITHOUT modifying the original RDS. Do not classify
# numeric 95/97/98/99 as missing; these are verified legitimate quantities.
# Substantive 'Not applicable' is separate from questionnaire non-administration.
stage2_script07_source_masks <- function(x) {
  source_na <- is.na(x)
  key <- if (is.factor(x) || is.character(x)) {
    y <- tolower(trimws(as.character(x)))
    gsub('[[:space:]-]+', '_', y)
  } else rep(NA_character_, length(x))
  valid <- !source_na & !is.na(key) & key %in% c('valid_skip','validskip')
  random <- !source_na & !is.na(key) & key %in% c('random_skip','randomskip')
  other <- !source_na & !is.na(key) &
    key %in% c('no_response','nonresponse','missing','invalid','refused',
               'not_reached','not_administered','not_administrated',
               'system_missing','invalid_response','missing_response',
               'not_responded','no_answer','')
  not_applicable <- !source_na & !is.na(key) &
    key %in% c('not_applicable','notapplicable')
  nonfinite <- if (is.numeric(x)) !source_na & !is.finite(x) else
    rep(FALSE,length(x))
  unavailable <- source_na | valid | random | other | nonfinite
  numeric_code_count <- function(z) {
    if (is.numeric(x)) sum(!source_na & is.finite(x) & x==z) else 0L
  }
  list(na=source_na,valid=valid,random=random,other=other,
       not_applicable=not_applicable,nonfinite=nonfinite,
       unavailable=unavailable,
       numeric_95=numeric_code_count(95),numeric_97=numeric_code_count(97),
       numeric_98=numeric_code_count(98),numeric_99=numeric_code_count(99))
}

# Verify the missingness classifier on known numeric and labelled inputs.
# This is a unit fixture, NOT a substitute for the source-data audit.
stage2_script07_source_mask_fixture <- function() {
  n <- stage2_script07_source_masks(c(95,97,98,99,NA_real_))
  f <- stage2_script07_source_masks(factor(
    c('valid_skip','random_skip','Not applicable',NA_character_),
    levels=c('valid_skip','random_skip','Not applicable')))
  isTRUE(identical(as.logical(n$unavailable),c(FALSE,FALSE,FALSE,FALSE,TRUE))) &&
    all(c(n$numeric_95,n$numeric_97,n$numeric_98,n$numeric_99)==1L) &&
    sum(f$valid)==1L && sum(f$random)==1L &&
    sum(f$not_applicable)==1L &&
    isTRUE(identical(as.logical(f$unavailable),c(TRUE,TRUE,FALSE,TRUE)))
}

# Reusable, deterministic coding function. Subsequent regression scripts should
# SOURCE this script with RUN_SCRIPT07_AUTOMATICALLY <- FALSE and call this
# helper; do NOT reimplement G10 transforms in a different script.
stage2_script07_prepare_analysis_view <- function(dat, used, mapping) {
  abort <- function(...) stop(paste0(...),call.=FALSE)
  check <- function(ok,label,detail='') {
    if (!isTRUE(ok)) abort('Approved G10 coding failed [',label,']: ',detail)
  }
  if (!is.data.frame(dat) || !all(used %in% names(dat)))
    abort('Missing source predictors needed for approved coding.')
  source_clean <- function(x) {
    mask <- stage2_script07_source_masks(x)
    if (is.numeric(x)) {
      y <- as.numeric(x)
      y[mask$unavailable] <- NA_real_
      return(y)
    }
    if (is.factor(x) || is.character(x)) {
      s <- as.character(x)
      s[mask$unavailable] <- NA_character_
      if (is.factor(x)) return(factor(s,levels=levels(x),ordered=is.ordered(x)))
      return(s)
    }
    abort('Unsupported source predictor class: ',paste(class(x),collapse=';'))
  }
  coding_rule <- function(v,x) {
    y <- source_clean(x)
    rule <- 'preserved_numeric_original_scale'
    ref <- ''
    if (v=='st_student_gender') {
      a <- tolower(trimws(as.character(y)))
      if (is.numeric(x)) {
        check(all(is.na(x) | x %in% c(1,2)), 'gender_source_1_2')
        a <- ifelse(x==1,'female',ifelse(x==2,'male',NA_character_))
      }
      check(all(is.na(a) | a %in% c('female','male')), 'gender_expected_labels')
      y <- factor(ifelse(a=='female','Female',ifelse(a=='male','Male',NA_character_)),
                  levels=c('Female','Male'))
      rule <- 'nominal_gender_Female_reference'; ref <- 'Female'
    } else if (v %in% c('st_digital_learning_weekend_hours',
                        'st_digital_leisure_weekend_hours')) {
      expected_weekend_levels <- c('None','Up to 1 hour',
                                   'More than 1 hour and up to 2 hours',
                                   'More than 2 hours and up to 3 hours',
                                   'More than 3 hours and up to 4 hours',
                                   'More than 4 hours and up to 5 hours',
                                   'More than 5 hours and up to 6 hours',
                                   'More than 6 hours and up to 7 hours',
                                   'More than 7 hours')
      check(is.factor(y) && is.ordered(y) &&
              identical(levels(y),expected_weekend_levels),
            'weekend_exact_nine_source_labels_and_order',v)
      y <- factor(as.character(y),levels=levels(y),ordered=FALSE)
      ref <- levels(y)[1L]; rule <- 'nine_nominal_daily_duration_categories_None_reference'
    } else if (v=='scdv_math_extra_activities') {
      # OECD MACTIV: ordinal *index* 0..5, NOT a count of distinct clubs.
      # The preserved source factor creation maps codes 0:5 to six labels.
      z <- mapping[mapping$renamed_variable==v,,drop=FALSE]
      check(nrow(z)==1L && grepl('levels = 0:5',z$r_transformation_code,fixed=TRUE),
            'MACTIV_source_mapping_0_5')
      if (is.factor(y)) {
        expected_mactiv_levels <- c(
          'No mathematics-related extra-curricular activities offered',
          paste0(1:5,' mathematics-related extra-curricular ',
                 ifelse(1:5==1,'activity offered','activities offered')))
        check(is.ordered(y) && identical(levels(y),expected_mactiv_levels),
              'MACTIV_verified_original_ordered_labels')
        y <- as.numeric(match(as.character(y),expected_mactiv_levels)-1L)
      } else if (is.numeric(y)) {
        check(all(is.na(y) | (y %in% 0:5)), 'MACTIV_numeric_0_5')
      } else abort('Cannot recover MACTIV 0..5 index without verified class.')
      rule <- 'MACTIV_validated_additive_index_0_to_5'
    } else if (v=='scdv_school_size') {
      check(is.numeric(y) && all(is.na(y) | y>0), 'school_size_positive')
      y <- log(y); rule <- 'natural_log_school_enrolment'
    } else if (v=='sc_num_data_projectors') {
      check(is.numeric(y) && all(is.na(y) | y>=0), 'projectors_nonnegative')
      y <- log1p(y); rule <- 'log1p_projectors_count'
    } else if (v=='scdv_total_math_teachers') {
      check(is.numeric(y) && all(is.na(y) | y>=0), 'TOTMATH_nonnegative')
      rule <- 'raw_math_teacher_count_provisional'
    } else if (v=='sc_disadvantaged_homes') {
      check(is.numeric(y) && all(is.na(y) | (y>=0 & y<=100)),
            'principal_disadvantage_0_100')
      rule <- 'principal_percentage_per_10pp_reporting_no_rescale'
    } else if (v=='st_total_class_periods_per_week') {
      check(is.numeric(y) && all(is.na(y) | y>=0), 'class_periods_nonnegative')
      rule <- 'raw_weekly_class_periods_pending_source_extremes'
    } else if (is.ordered(y)) {
      # Never allow implicit contr.poly in formulae. Each additional
      # categorical factor needs a separately documented nominal rule.
      abort('Unapproved ordered-factor coding in final scenario: ',v)
    } else if (is.factor(y)) {
      rule <- 'nominal_source_factor_treatment_reference_first_level'
      ref <- levels(y)[1L]
      y <- factor(as.character(y),levels=levels(y),ordered=FALSE)
    } else {
      check(is.numeric(y), 'continuous_must_be_numeric',v)
    }
    list(value=y,rule=rule,reference=ref)
  }
  used <- unique(as.character(used))
  check(length(used)>0L && !anyNA(used) && all(nzchar(used)),
        'nonempty_approved_predictor_list')
  raw_missing <- function(x) stage2_script07_source_masks(x)$unavailable
  prepared <- list()
  code_info <- list()
  for (v in used) {
    sm <- stage2_script07_source_masks(dat[[v]])
    cv <- coding_rule(v,dat[[v]])
    prepared[[v]] <- cv$value
    x <- cv$value
    obs <- !is.na(x) & (if (is.numeric(x)) is.finite(x) else TRUE)
    check(identical(unname(obs),unname(!sm$unavailable)),
          'source_mask_and_prepared_observation_parity',v)
    code_info[[v]] <- data.frame(variable=v,source_class=paste(class(dat[[v]]),collapse=';'),
                                 new_class=paste(class(x),collapse=';'),coding_rule=cv$rule,
                                 reference=cv$reference,n_observed=sum(obs),
                                 n_unavailable=sum(!obs),
                                 n_source_system_NA=sum(sm$na),
                                 n_source_valid_skip=sum(sm$valid),
                                 n_source_random_skip=sum(sm$random),
                                 n_source_other_labelled_nonresponse=sum(sm$other),
                                 n_source_not_applicable_retained=sum(sm$not_applicable),
                                 n_source_nonfinite=sum(sm$nonfinite),
                                 n_source_numeric_95=sm$numeric_95,
                                 n_source_numeric_97=sm$numeric_97,
                                 n_source_numeric_98=sm$numeric_98,
                                 n_source_numeric_99=sm$numeric_99,
                                 n_design_skip_labels=sum(sm$valid)+sum(sm$random),
                                 n_distinct_observed=length(unique(as.character(x[obs]))),
                                 min_numeric=if(is.numeric(x)&&any(obs)) min(x[obs]) else NA_real_,
                                 max_numeric=if(is.numeric(x)&&any(obs)) max(x[obs]) else NA_real_,
                                 source_missing_count=sum(raw_missing(dat[[v]])),stringsAsFactors=FALSE)
  }
  list(data = prepared, coding_table = do.call(rbind,code_info))
}

run_stage2_script07 <- function(
    data_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2_1.rds',
    version_csv = 'data/private/metadata/2022/stage2_dataset_version_register.csv',
    specification_csv = 'data/private/metadata/2022/stage2_script06_specification_decisions.csv',
    candidate_csv = 'data/private/metadata/2022/stage2_v2_script05_candidate_decisions.csv',
    pair_csv = 'data/private/metadata/2022/stage2_v2_script05_pair_decisions.csv',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    script06_run = 'output/private/inferential_modeling/2022/cross_block_model_readiness/run_20261115_175549_pid23000',
    g04_run = 'output/private/inferential_modeling/2022/g04_design_validation/run_20261114_083514_pid85127',
    output_root = 'output/private/inferential_modeling/2022/model_specification_implementation',
    expected_data_md5 = 'e091b85fba2b2962949f4538dc26d961',
    expected_mapping_md5 = 'd07f8c2c936de3714bc381f1723be587',
    min_school_category_n = 10L,
    flag_max_expanded_vif = 10,
    flag_min_student_retention = 0.75
) {
  abort <- function(...) stop(paste0(...), call. = FALSE)
  fmt <- function(x) { y <- trimws(as.character(x)); y[is.na(y)] <- ''; y }
  md5 <- function(p) {
    if (!file.exists(p)) abort('Required source missing: ', p)
    v <- unname(tools::md5sum(p))
    if (length(v) != 1L || is.na(v)) abort('Cannot checksum: ', p)
    as.character(v)
  }
  csv_in <- function(p, canonical_mapping = FALSE) {
    if (!file.exists(p)) abort('Required CSV missing: ', p)
    if (canonical_mapping) {
      # The canonical mapping contains historical bare CRs WITHIN quoted fields.
      # Normalise them IN MEMORY ONLY, after hashing the original file.
      n <- file.info(p)$size
      if (is.na(n) || n <= 0 || n > 1e8) abort('Invalid mapping byte count.')
      b <- readBin(p, 'raw', n = as.integer(n))
      if (length(b) != n) abort('Incomplete mapping byte read.')
      txt <- rawToChar(b)
      Encoding(txt) <- 'UTF-8'
      if (!isTRUE(validUTF8(txt))) abort('Canonical mapping is not UTF-8: ', p)
      txt <- sub('^\ufeff', '', txt, useBytes = TRUE)
      txt <- gsub('\r\n', '\n', txt, fixed = TRUE, useBytes = TRUE)
      txt <- gsub('\r', ' ', txt, fixed = TRUE, useBytes = TRUE)
      z <- tryCatch(utils::read.csv(text = txt, stringsAsFactors = FALSE,
                                    check.names = FALSE, na.strings = character(), fill = FALSE),
                    error = function(e) abort('Mapping parse error: ', conditionMessage(e)))
    } else {
      z <- tryCatch(utils::read.csv(p, stringsAsFactors = FALSE,
                                    check.names = FALSE, fileEncoding = 'UTF-8',
                                    na.strings = character(), fill = FALSE),
                    error = function(e) abort('CSV parse error [', p, ']: ', conditionMessage(e)))
    }
    names(z) <- sub('^\ufeff', '', names(z))
    if (!is.data.frame(z) || anyDuplicated(names(z)))
      abort('Malformed/duplicate CSV headers: ', p)
    z
  }
  need_cols <- function(d, v, nm) {
    bad <- setdiff(v, names(d))
    if (length(bad)) abort(nm, ' lacks columns: ', paste(bad, collapse = ', '))
  }
  same_set <- function(a, b) setequal(fmt(a), fmt(b)) &&
    length(unique(fmt(a))) == length(unique(fmt(b)))
  check <- function(ok, label, detail = '') {
    if (!isTRUE(ok)) abort('PRE-ESTIMATION INTEGRITY STOP [', label, ']: ', detail)
  }
  if (flag_min_student_retention <= 0 || flag_min_student_retention > 1 ||
      min_school_category_n < 2) abort('Invalid review thresholds.')
  
  check(stage2_script07_source_mask_fixture(),
        'source_skip_label_and_numeric_special_code_fixture')
  
  # ---- Gate A: source-provenance checks BEFORE creating output -----------
  source_paths <- c(v21 = data_rds, version_register = version_csv,
                    specification_register = specification_csv, candidate_decisions = candidate_csv,
                    correlated_pairs = pair_csv, canonical_mapping = mapping_csv,
                    script06_membership = file.path(script06_run,
                                                    '02b_MODEL_SCENARIO_MEMBERSHIP_AND_RESEARCHER_ROLES.csv'),
                    script06_catalogue = file.path(script06_run,
                                                   '02_PROVISIONAL_MODEL_SCENARIO_CATALOGUE.csv'),
                    script06_integrity = file.path(script06_run,
                                                   '14_SCRIPT06_INTEGRITY_CHECKS.csv'),
                    script06_source_manifest = file.path(script06_run,
                                                         '15_READ_ONLY_AUTHORITATIVE_SOURCE_MANIFEST.csv'),
                    script06_sample_audit = file.path(script06_run,
                                                      '03_JOINT_COMPLETE_CASE_AND_SCHOOL_COVERAGE_BY_OUTCOME.csv'),
                    script06_readiness = file.path(script06_run,
                                                   '16_SCRIPT06_READINESS_FOR_RESEARCHER_SELECTION.csv'),
                    script06_supplementary_pairs = file.path(script06_run,
                                                             '06e_SCRIPT05_SUPPLEMENTARY_PAIR_MODEL_SCENARIO_CROSSWALK.csv'),
                    g04_checks = file.path(g04_run, 'G04_IMPLEMENTATION_CHECKS.csv'),
                    g04_numeric = file.path(g04_run,
                                            'G04_MANUAL_VS_SURVEY_NUMERIC_COMPARISONS.csv'))
  for (p in source_paths) if (!file.exists(p)) abort('Required evidence not found: ', p)
  begin_hash <- vapply(source_paths, md5, character(1))
  check(identical(unname(begin_hash['v21']), expected_data_md5), 'v21_md5',
        paste('Observed', begin_hash['v21']))
  check(identical(unname(begin_hash['canonical_mapping']), expected_mapping_md5),
        'controlled_mapping_md5', paste('Observed', begin_hash['canonical_mapping'],
                                        '; expected', expected_mapping_md5, '. Do not edit this script to bypass the check.'))
  
  versions <- csv_in(version_csv)
  decisions <- csv_in(specification_csv)
  candidates <- csv_in(candidate_csv)
  pairs <- csv_in(pair_csv)
  mapping <- csv_in(mapping_csv, TRUE)
  member <- csv_in(source_paths['script06_membership'])
  catalogue <- csv_in(source_paths['script06_catalogue'])
  s06checks <- csv_in(source_paths['script06_integrity'])
  s06manifest <- csv_in(source_paths['script06_source_manifest'])
  s06readiness <- csv_in(source_paths['script06_readiness'])
  s06supplement <- csv_in(source_paths['script06_supplementary_pairs'])
  g04checks <- csv_in(source_paths['g04_checks'])
  g04numeric <- csv_in(source_paths['g04_numeric'])
  need_cols(versions, c('dataset_version','md5','status'), 'version register')
  need_cols(decisions, c('decision_id','researcher_status','researcher_decision_override'), 'G01-G16')
  need_cols(candidates, c('cleaned_variable','reviewer_decision'), 'candidate register')
  need_cols(pairs, c('var_a','var_b','pair_decision'), 'pair register')
  need_cols(mapping, c('original_variable_name','renamed_variable','broad_learning_context',
                       'r_transformation_code'), 'mapping')
  need_cols(member, c('scenario','domain','term_order','variable','level'), 'Script 06 membership')
  need_cols(catalogue, c('scenario','domain','n_source_predictors'), 'Script 06 catalogue')
  need_cols(s06checks, c('status','check'), 'Script 06 checks')
  need_cols(s06readiness, c('status','n_scenarios',
                            'n_scenario_outcome_evaluations','n_rank_deficient_model_matrices',
                            'n_scenario_outcome_evaluations_flagged_sample',
                            'n_school_variable_distribution_flags'), 'Script 06 readiness')
  need_cols(s06supplement, c('var_a','var_b','n_provisional_scenarios_joint',
                             'approved_pair_registry_membership','disposition'),
            'Script 06 supplementary pair crosswalk')
  need_cols(s06manifest, c('role','md5_end','unchanged'), 'Script 06 source manifest')
  need_cols(g04checks, c('check','status'), 'G04 checks')
  need_cols(g04numeric, c('manual_estimate','survey_estimate',
                          'manual_sampling_variance','survey_sampling_variance'), 'G04 benchmark')
  check(nrow(decisions)==16L && same_set(decisions$decision_id,
                                         sprintf('G%02d',1:16)), 'G01_G16_complete')
  check(all(fmt(decisions$researcher_status) == 'APPROVED'), 'all_approvals')
  drow <- function(id) decisions[match(id,decisions$decision_id),,drop=FALSE]
  check(grepl('CONDITIONAL', drow('G16')$researcher_decision_override,
              ignore.case = TRUE), 'G16_is_conditional')
  check(nrow(versions)==2L && any(versions$dataset_version=='v2_1') &&
          versions$md5[match('v2_1',versions$dataset_version)]==expected_data_md5 &&
          grepl('ADOPTED', versions$status[match('v2_1',versions$dataset_version)]),
        'dataset_version_adopted')
  check(nrow(mapping)==1225L && ncol(mapping)==42L &&
          !anyDuplicated(mapping$renamed_variable), 'canonical_mapping_structure')
  for (nm in c('icdv_ict_online_practices', 'icdv_ict_support_feedback_self',
               'icdv_ict_support_feedback')) {
    z <- mapping[mapping$renamed_variable==nm,,drop=FALSE]
    check(nrow(z)==1L && z$broad_learning_context == 'In and Out',
          'G07_cross_context_mapping', nm)
  }
  check(nrow(candidates)==274L && !anyDuplicated(candidates$cleaned_variable),
        'candidate_inventory_274')
  check(nrow(pairs)==12L && !anyDuplicated(paste(pmin(pairs$var_a,pairs$var_b),
                                                 pmax(pairs$var_a,pairs$var_b))), 'pair_decisions_12')
  check(nrow(catalogue)==21L && nrow(member)==204L &&
          length(unique(member$scenario))==21L, 'original_script06_scenarios')
  check(nrow(s06checks)==15L && all(s06checks$status=='PASS'),
        'Script06_integrity_15PASS')
  check(nrow(s06readiness)==1L &&
          identical(fmt(s06readiness$status),
                    'PROCEED_TO_RESEARCHER_MODEL_SPECIFICATION_REVIEW_NO_REGRESSION_APPROVAL') &&
          as.integer(s06readiness$n_scenarios)==21L &&
          as.integer(s06readiness$n_scenario_outcome_evaluations)==59L &&
          as.integer(s06readiness$n_rank_deficient_model_matrices)==0L &&
          as.integer(s06readiness$n_scenario_outcome_evaluations_flagged_sample)==0L &&
          as.integer(s06readiness$n_school_variable_distribution_flags)==0L,
        'accepted_Script06_v161_21_scenarios_59_checks_readiness')
  check(nrow(s06supplement)==2L &&
          setequal(paste(s06supplement$var_a,s06supplement$var_b,sep='|'),
                   c('sc_parents_initiative_behavior|sc_parents_initiative_progress',
                     'sc_teachers_initiative_behavior|sc_teachers_initiative_progress')) &&
          all(as.integer(s06supplement$n_provisional_scenarios_joint)==0L) &&
          all(toupper(fmt(s06supplement$approved_pair_registry_membership))=='FALSE') &&
          all(fmt(s06supplement$disposition)==
                'UNAPPROVED_DESCRIPTIVE_FLAG_NOT_USED_TO_SELECT_MODELS'),
        'Script05_supplementary_pairs_not_coincluded_or_automatically_approved')
  check(nrow(g04checks)==86L && all(g04checks$status=='PASS') &&
          nrow(g04numeric)==90L, 'G04_86PASS_90comparisons')
  numeric_cols <- c('manual_estimate','survey_estimate',
                    'manual_sampling_variance','survey_sampling_variance')
  for (z in numeric_cols) g04numeric[[z]] <- as.numeric(g04numeric[[z]])
  check(all(vapply(g04numeric[numeric_cols],function(x) all(is.finite(x)),logical(1))),
        'G04_numeric_finite')
  approximate <- function(a,b,tol=1e-6) all(abs(a-b)<=tol*pmax(1,abs(a),abs(b)))
  check(approximate(g04numeric$manual_estimate,g04numeric$survey_estimate) &&
          approximate(g04numeric$manual_sampling_variance,
                      g04numeric$survey_sampling_variance),
        'G04_independent_numeric_agreement')
  check(same_set(member$scenario,catalogue$scenario) ||
          setequal(unique(member$scenario),catalogue$scenario),
        'Script06_scenario_ids_consistent')
  check(!anyDuplicated(paste(member$scenario,member$variable,sep='|')),
        'no_repeated_membership')
  member$term_order <- as.integer(member$term_order)
  check(!anyNA(member$term_order), 'term_orders_numeric')
  for (s in catalogue$scenario) {
    x <- member[member$scenario==s,,drop=FALSE]
    check(nrow(x)==as.integer(catalogue$n_source_predictors[catalogue$scenario==s]),
          'archived_scenario_member_count',s)
    check(identical(sort(x$term_order),seq_len(nrow(x))), 'contiguous_term_order',s)
  }
  check(all(member$variable %in% candidates$cleaned_variable),
        'historical_members_reconciled_to_274')
  bad_hold <- unique(member$variable[
    member$variable %in% candidates$cleaned_variable[
      candidates$reviewer_decision == 'hold_pending_review']])
  check(length(bad_hold)==0L, 'no_held_candidates_in_scenarios',paste(bad_hold,collapse=', '))
  check(!any(c('st_student_grade_level','stdv_student_grade') %in%
               member$variable[member$scenario!='A1_grade_instead_of_age']),
        'G10_grade_hold')
  check(all(fmt(s06manifest$unchanged)=='TRUE'), 'accepted_Script06_sources_unchanged')
  role_to_current <- c(v21_dataset='v21',
                       canonical_mapping='canonical_mapping',
                       candidate_decisions='candidate_decisions',
                       pair_decisions='correlated_pairs',
                       dataset_version_register='version_register')
  for (role in names(role_to_current)) {
    j <- match(role,s06manifest$role)
    key <- role_to_current[[role]]
    check(!is.na(j) && identical(fmt(s06manifest$md5_end[j]),
                                 fmt(begin_hash[key])),
          paste0('accepted_Script06_forward_provenance_',role))
  }
  
  dat <- readRDS(data_rds)
  check(is.data.frame(dat) && nrow(dat)==8096L && ncol(dat)==1099L,
        'v21_dimensions')
  required_pv <- unlist(lapply(c('MATH','READ','SCIE'), function(x)
    paste0('PV',1:10,x)),use.names=FALSE)
  reps <- paste0('W_FSTURWT',1:80)
  ids <- c('student_id','school_id')
  design <- c('W_FSTUWT',reps,required_pv)
  all_source_terms <- unique(member$variable)
  needed <- unique(c(ids,design,all_source_terms))
  check(all(needed %in% names(dat)), 'v21_variables',
        paste(setdiff(needed,names(dat)),collapse=', '))
  check(!anyDuplicated(fmt(dat$student_id)) &&
          all(nzchar(fmt(dat$student_id))) &&
          length(unique(fmt(dat$school_id)))==279L &&
          all(nzchar(fmt(dat$school_id))), 'student_school_ids')
  check(all(vapply(dat[design],is.numeric,logical(1))) &&
          all(vapply(dat[design],function(x) all(is.finite(x)),logical(1))) &&
          all(dat$W_FSTUWT>0) && all(vapply(dat[reps],function(x) all(x>=0),logical(1))),
        'G04_design_variable_integrity')
  check(!anyNA(dat[required_pv]), 'all_thirty_PVs')
  check(nrow(dat)==as.integer(versions$n_students[versions$dataset_version=='v2_1']),
        'version_dimensions_reconciled')
  
  # ---- Gate B: create a NEW, non-overwriting run; retain failure trace ----
  dir.create(output_root,showWarnings=FALSE,recursive=TRUE)
  out <- file.path(output_root,
                   paste0('run_',format(Sys.time(),'%Y%m%d_%H%M%S'),'_pid',Sys.getpid()))
  if (dir.exists(out) || !dir.create(out, showWarnings=FALSE))
    abort('Cannot create unique output directory: ',out)
  written <- character()
  csv_out <- function(x, filename) {
    p <- file.path(out,filename)
    if (file.exists(p)) abort('Refusing output overwrite: ',p)
    utils::write.csv(x,p,row.names=FALSE,na='',fileEncoding='UTF-8')
    written <<- c(written,filename)
  }
  rds_out <- function(x, filename) {
    p <- file.path(out,filename)
    if (file.exists(p)) abort('Refusing output overwrite: ',p)
    saveRDS(x,p,version=3)
    written <<- c(written,filename)
  }
  txt_out <- function(x, filename) {
    p <- file.path(out,filename)
    if (file.exists(p)) abort('Refusing output overwrite: ',p)
    writeLines(enc2utf8(x),p,useBytes=TRUE)
    written <<- c(written,filename)
  }
  
  result <- tryCatch({
    source_manifest <- data.frame(role=names(source_paths),path=unname(source_paths),
                                  md5_start=unname(begin_hash),stringsAsFactors=FALSE)
    csv_out(data.frame(decision_id=decisions$decision_id,
                       researcher_status=decisions$researcher_status,
                       approval_is_not_estimation_authorization=TRUE,
                       stringsAsFactors=FALSE),'01_APPROVAL_GATE.csv')
    
    # ---- 1. Final approved scenarios, by exactly archived variable list ----
    roles <- c(
      B0_student_background='baseline_sensitivity',
      B1_background_school_scale='common_primary_baseline',
      I1_in_school_core='primary_in_school',
      I2_in_school_plus_feedback='secondary_cross_context_extension',
      O1_out_of_school_core='primary_out_of_school',
      O2_out_of_school_plus_information='secondary_cross_context_extension',
      C1_combined_ict_core='primary_combined_ict',
      C2_combined_plus_feedback='secondary_cross_context_extension',
      L1_combined_plus_dispositions='substantive_secondary_dispositions',
      L2_combined_plus_instruction='broad_adjustment_sensitivity',
      M1_math_exposure_reasoning='math_substantive_secondary',
      M2_math_school_staffing='conditional_math_sensitivity',
      K1_school_soc_context='school_socioeconomic_sensitivity',
      K2_school_resource_context='school_resource_climate_sensitivity',
      A2_school_availability_instead_of_quality='targeted_measurement_sensitivity',
      A3_home_ict_availability='targeted_measurement_sensitivity',
      A4_rATCMP2_reconstruction='conditional_lower_priority_school_ICT',
      A5_school_computer_availability='conditional_lower_priority_school_ICT')
    check(all(names(roles) %in% catalogue$scenario), 'approved_scenarios_present')
    # The archived A1 scenario remains an audit record only; H1/H2 are HLM
    # feasibility screens, not final HLM equations.
    held <- c('A1_grade_instead_of_age','H1_hlm_student_and_school_scale',
              'H2_hlm_school_ict_context')
    check(setequal(c(names(roles),held),catalogue$scenario), 'all_21_scenarios_dispositioned')
    source_sets <- lapply(names(roles),function(s) {
      x <- member[member$scenario==s,,drop=FALSE]
      x$variable[order(x$term_order)]
    })
    names(source_sets) <- names(roles)
    in_block <- setdiff(source_sets[['I1_in_school_core']],
                        source_sets[['B1_background_school_scale']])
    out_block <- setdiff(source_sets[['O1_out_of_school_core']],
                         source_sets[['B1_background_school_scale']])
    u_vars <- unique(c(source_sets[['B1_background_school_scale']],in_block,out_block))
    check(length(u_vars)==12L, 'nested_union_12_unique_source_predictors')
    check(!setequal(u_vars,source_sets[['C1_combined_ict_core']]),
          'C1_is_not_full_context_union')
    source_sets[['U1_complete_in_out_union']] <- u_vars
    roles <- c(roles,U1_complete_in_out_union='nested_block_common_sample_ONLY')
    do_not_fit <- c(A1_grade_instead_of_age='held_grade_under_G10_C',
                    H1_hlm_student_and_school_scale='conditional_HLM_structure_only',
                    H2_hlm_school_ict_context='conditional_HLM_structure_only')
    
    # ---- 2. Prepare temporary transformed predictor view (no source edits) -
    used <- unique(unlist(source_sets,use.names=FALSE))
    prep <- stage2_script07_prepare_analysis_view(dat,used,mapping)
    prepared <- prep$data
    coding_table <- prep$coding_table
    sid <- fmt(dat$student_id)
    sch <- fmt(dat$school_id)
    dd <- as.data.frame(prepared,stringsAsFactors=FALSE,check.names=FALSE)
    csv_out(coding_table,'03_VARIABLE_CODING_TRANSFORMATION_AUDIT.csv')
    
    # The source dataset is never modified. This separate audit distinguishes
    # questionnaire routing, genuine NA, and valid numeric 95/97/98/99.
    # Include moderation-only source variables WITHOUT adding them to the
    # executable primary-model analysis_view or their eligibility masks.
    moderation_only <- c('stdv_work_for_pay',
                         'st_total_homework_time_all_subjects')
    audit_variables <- unique(c(used,moderation_only))
    check(all(audit_variables %in% names(dat)),
          'moderation_only_source_variables_available')
    measurement_rows <- lapply(audit_variables,function(v) {
      src <- dat[[v]]
      m <- stage2_script07_source_masks(src)
      maprow <- mapping[match(v,mapping$renamed_variable),,drop=FALSE]
      check(nrow(maprow)==1L && !is.na(maprow$renamed_variable),
            'source_measurement_metadata_present',v)
      numerical <- is.numeric(src)
      valid_num <- if(numerical) src[!m$unavailable] else numeric(0)
      construct_class <- if(v=='sc_disadvantaged_homes') 'percentage_0_to_100'
      else if(v=='scdv_internet_connected_computers') 'proportion_RATCMP2_0_to_1'
      else if(v=='scdv_math_extra_activities') 'school_additive_index_0_to_5'
      else if(v %in% c('icdv_ict_outside_class_self',
                       'icdv_ict_support_feedback_self')) 'reconstructed_mean_1_to_5'
      else if(isTRUE(grepl('WLE',as.character(maprow$variable_description),ignore.case=TRUE)))
        'OECD_WLE_numeric_index'
      else if(is.ordered(src)) 'ordered_factor_source'
      else if(is.factor(src)) 'nominal_factor_source'
      else if(numerical) 'numeric_original_scale' else 'other_source_type'
      data.frame(variable=v,original_pisa_code=as.character(maprow$original_variable_name),
                 measurement_interpretation=construct_class,
                 included_in_approved_scenario=v %in% used,
                 moderation_only_source=v %in% moderation_only,
                 source_class=paste(class(src),collapse=';'),
                 source_n_levels=if(is.factor(src)) nlevels(src) else NA_integer_,
                 n_system_NA=sum(m$na), n_valid_skip=sum(m$valid),
                 n_random_skip=sum(m$random),
                 n_other_labelled_nonresponse=sum(m$other),
                 n_not_applicable_retained=sum(m$not_applicable),
                 n_nonfinite_numeric=sum(m$nonfinite),
                 n_numeric_95=m$numeric_95,n_numeric_97=m$numeric_97,
                 n_numeric_98=m$numeric_98,n_numeric_99=m$numeric_99,
                 n_available=sum(!m$unavailable),
                 min_numeric=if(length(valid_num)) min(valid_num) else NA_real_,
                 max_numeric=if(length(valid_num)) max(valid_num) else NA_real_,
                 stringsAsFactors=FALSE)
    })
    source_measurement <- do.call(rbind,measurement_rows)
    csv_out(source_measurement,'02_SOURCE_SKIP_AND_MEASUREMENT_AUDIT.csv')
    check(all(source_measurement$n_available ==
                nrow(dat)-source_measurement$n_system_NA-
                source_measurement$n_valid_skip-
                source_measurement$n_random_skip-
                source_measurement$n_other_labelled_nonresponse-
                source_measurement$n_nonfinite_numeric),
          'source_skip_and_missingness_partitions_exact')
    bounded_checks <- list(
      sc_disadvantaged_homes=c(0,100),
      scdv_internet_connected_computers=c(0,1),
      icdv_ict_outside_class_self=c(1,5),
      icdv_ict_support_feedback_self=c(1,5))
    for(v in intersect(names(bounded_checks),audit_variables)) {
      src <- dat[[v]]
      limits <- bounded_checks[[v]]
      check(is.numeric(src) && all(is.na(src) |
                                     (is.finite(src) & src>=limits[1L]-1e-8 & src<=limits[2L]+1e-8)),
            'source_verified_bounded_numeric_measure',v)
    }
    check(is.ordered(dat[['stdv_work_for_pay']]) &&
            nlevels(dat[['stdv_work_for_pay']])==11L &&
            is.ordered(dat[['st_total_homework_time_all_subjects']]) &&
            nlevels(dat[['st_total_homework_time_all_subjects']])==6L,
          'G14_moderation_original_ordered_factor_levels_preserved')
    # A labelled skip excludes a case from a given model. Never treat its
    # text as a substantive predictor or silently treat numeric 95--99 as NA.
    check(!any(source_measurement$n_valid_skip[
      source_measurement$included_in_approved_scenario]>0L) &&
        !any(source_measurement$n_random_skip[
          source_measurement$included_in_approved_scenario]>0L),
      'approved_scenarios_no_labelled_routing_skips_in_current_data')
    
    functional_sensitivities <- data.frame(
      source_predictor=c('scdv_school_size','sc_num_data_projectors',
                         'scdv_math_extra_activities','st_digital_learning_weekend_hours',
                         'st_digital_leisure_weekend_hours','stdv_escs_index',
                         'stdv_ict_resources','icdv_ict_outside_class_self',
                         'icdv_ict_support_feedback_self','scdv_total_math_teachers',
                         'st_total_class_periods_per_week','scdv_internet_connected_computers'),
      approved_provisional_form=c('log(enrolment)','log1p(projectors)',
                                  'numeric_OECD_additive_index_0_5','nine_level_nominal_per_day',
                                  'nine_level_nominal_per_day','original_linear_index',
                                  'original_linear_index','original_1_to_5_mean',
                                  'original_1_to_5_mean','original_count_conditional',
                                  'original_count_conditional','original_ratio_conditional'),
      planned_alternative=c('raw_count_and_selected_nonlin',
                            'raw_count_and_selected_nonlin','six_category_nominal',
                            'predefined_ordinal_duration_score_no_exact_hours',
                            'predefined_ordinal_duration_score_no_exact_hours',
                            'nonlinear_spline_or_quadratic_if_theory_led',
                            'nonlinear_and_ESCS_coefficient_stability',
                            'nonlinear_composite_scale_sensitivity',
                            'nonlinear_composite_scale_sensitivity',
                            'log1p_count_and_size_overlap_audit',
                            'source_verified_extremes_and_nonlin',
                            'fixed_v2_vs_v21_common_sample_then_extended_v21'),
      status='PLANNED_SENSITIVITY_NOT_ESTIMATED',stringsAsFactors=FALSE)
    csv_out(functional_sensitivities,
            '03b_APPROVED_FUNCTIONAL_FORM_SENSITIVITY_PLAN.csv')
    
    # ---- 3. Distinct-school consistency checks and source extremes --------
    school_vars <- used[grepl('^(sc_|scdv_)',used)]
    school_checks <- list()
    first_school <- !duplicated(sch)
    for (v in school_vars) {
      x <- dat[[v]]
      inconsistent <- vapply(split(x,sch),function(z) {
        unique_values <- as.character(z)
        unique_values[is.na(unique_values)] <- '<SYSTEM_NA>'
        length(unique(unique_values))>1L
      },logical(1))
      check(!any(inconsistent),'school_level_value_invariance',v)
      z <- x[first_school]
      q <- if(is.numeric(z)) as.numeric(z) else suppressWarnings(as.numeric(as.character(z)))
      school_checks[[v]] <- data.frame(variable=v,n_schools=length(z),
                                       n_observed=sum(!is.na(z)),n_missing=sum(is.na(z)),
                                       min_source=if(any(is.finite(q))) min(q,na.rm=TRUE) else NA_real_,
                                       max_source=if(any(is.finite(q))) max(q,na.rm=TRUE) else NA_real_,
                                       invariant_by_school=TRUE,stringsAsFactors=FALSE)
    }
    csv_out(do.call(rbind,school_checks),
            '04_SCHOOL_LEVEL_CONSISTENCY_AND_DISTRIBUTION.csv')
    prompts <- list()
    prompt <- function(var, issue, condition) {
      x <- dat[[var]]
      flagged <- which(first_school & !is.na(x) & condition(x))
      prompts[[length(prompts)+1L]] <<- data.frame(variable=var,issue=issue,
                                                   n_school_records_flagged=length(flagged),
                                                   distinct_school_ids=paste(sch[flagged],collapse=';'),
                                                   source_values=paste(as.character(x[flagged]),collapse=';'),
                                                   status=if(length(flagged)>0L) 'REQUIRES_SOURCE_REVIEW' else 'NOT_TRIGGERED',
                                                   stringsAsFactors=FALSE)
    }
    prompt('sc_num_data_projectors','VERIFY_PROJECTOR_COUNTS_OVER_100',
           function(x) as.numeric(x)>100)
    prompt('scdv_school_size','REVIEW_SCHOOL_ENROLMENT_OVER_5000',
           function(x) as.numeric(x)>5000)
    prompt('scdv_total_math_teachers','VERIFY_ZERO_MATH_TEACHER_SOURCE_COUNTS',
           function(x) as.numeric(x)==0)
    prompt('sc_disadvantaged_homes','HIGH_VALID_PERCENTAGES_95_99_NOT_GENERIC_MISSING',
           function(x) as.numeric(x)>=95 & as.numeric(x)<=99)
    # Class periods are student-reported; not invariant by school.
    x <- dat[['st_total_class_periods_per_week']]
    cls_flag <- which(is.finite(x) & (x==0 | x>60))
    prompts[[length(prompts)+1L]] <- data.frame(
      variable='st_total_class_periods_per_week',
      issue='VERIFY_ZERO_OR_OVER_60_WEEKLY_CLASS_PERIODS',
      n_school_records_flagged=length(unique(sch[cls_flag])),
      distinct_school_ids=paste(unique(sch[cls_flag]),collapse=';'),
      source_values=paste(utils::head(sort(unique(x[cls_flag])),30),collapse=';'),
      status=if(length(cls_flag)) 'REQUIRES_SOURCE_REVIEW' else 'NOT_TRIGGERED',
      stringsAsFactors=FALSE)
    prompts_df <- do.call(rbind,prompts)
    csv_out(prompts_df,'05_SOURCE_EXTREMES_AND_CODING_REVIEW_PROMPTS.csv')
    
    # ---- 4. Actual model formulas, masks, rank, factor support -------------
    domain_pvs <- lapply(c('MATH','READ','SCIE'),
                         function(dom) paste0('PV',1:10,dom))
    names(domain_pvs) <- c('MATH','READ','SCIE')
    eligibility <- function(v,domain) {
      obs <- lapply(v, function(nm) {
        x <- dd[[nm]]
        if (is.numeric(x)) is.finite(x) else !is.na(x)
      })
      out <- Reduce('&',obs)
      out & Reduce('&',lapply(dat[domain_pvs[[domain]]],is.finite)) &
        is.finite(dat$W_FSTUWT) & dat$W_FSTUWT>0 &
        Reduce('&',lapply(dat[reps],function(x) is.finite(x) & x>=0))
    }
    terms_map <- stats::setNames(names(dd),names(dd))
    # Names in the *temporary* frame are identical to original predictors.
    # The corresponding coding map makes transformed values unambiguous.
    # Never run these formulas on the original RDS without preparing the view.
    model_catalogue <- list()
    models <- list()
    masks <- list()
    model_preflights <- list()
    per_school_rows <- list()
    expanded_term_rows <- list()
    missing_rows <- list()
    factor_rows <- list()
    for (id in names(source_sets)) {
      vv <- source_sets[[id]]
      base <- if(id=='U1_complete_in_out_union') c('MATH','READ','SCIE') else {
        strsplit(catalogue$domain[match(id,catalogue$scenario)],';',fixed=TRUE)[[1L]]
      }
      formula <- stats::reformulate(vv,response='PV_PLACEHOLDER_FOR_EACH_DOMAIN')
      # Formula is a TEMPLATE: actual outcome is one of 10 PV columns.
      formula_text <- paste(deparse(formula,width.cutoff=500L),collapse='')
      formula_for_matrix <- stats::reformulate(vv)
      term_rules <- unname(coding_table$coding_rule[
        match(vv,coding_table$variable)])
      check(length(term_rules)==length(vv) &&
              !anyNA(term_rules) && all(nzchar(term_rules)),
            'complete_model_term_rules',id)
      models[[id]] <- list(scenario=id,role=unname(roles[id]),
                           source_variables=vv,
                           transformed_variable_names=vv,
                           term_rules=term_rules,
                           allowed_outcomes=base,
                           design_formula_template=formula_text,
                           design_formula_rhs=paste(vv,collapse=' + '),
                           is_achievement_model_estimated=FALSE)
      for (dom in base) {
        key <- paste(id,dom,sep='__')
        m <- eligibility(vv,dom)
        masks[[key]] <- m
        n <- sum(m)
        scn <- length(unique(sch[m]))
        form <- formula_for_matrix
        expanded <- NA_integer_; rank <- NA_integer_
        condition <- NA_real_; max_vif <- NA_real_
        failure <- ''; n_dummy <- 0L
        factor_lowest_schools <- NA_integer_
        if(n < 50L || scn < 30L) {
          failure <- 'Insufficient students or distinct schools for model-matrix audit'
        } else {
          slice <- dd[m,vv,drop=FALSE]
          for (v in vv) if (is.factor(slice[[v]])) {
            x <- droplevels(slice[[v]])
            slice[[v]] <- x
            levels_present <- levels(x)
            ref_expected <- coding_table$reference[match(v,coding_table$variable)]
            if(nzchar(ref_expected) &&
               (length(levels_present)==0L || levels_present[1L]!=ref_expected)) {
              failure <- paste0('Approved factor reference missing/changed for ',v,
                                ': expected ',ref_expected)
            }
            counts <- table(x)
            cat_schools <- vapply(levels_present,function(level)
              length(unique(sch[m][as.character(x)==level])),integer(1))
            factor_rows[[length(factor_rows)+1L]] <- data.frame(
              scenario=id,outcome=dom,variable=v,
              n_levels=length(levels_present),
              reference=levels_present[1L],
              smallest_category_students=if(length(counts)) min(counts) else 0L,
              smallest_category_schools=if(length(cat_schools)) min(cat_schools) else 0L,
              category_review_flag=any(cat_schools<min_school_category_n),
              stringsAsFactors=FALSE)
            if (length(levels_present)<2L) failure <- paste0('Factor ',v,' has <2 observed levels')
            if(length(cat_schools)>0) factor_lowest_schools <-
              min(c(factor_lowest_schools,cat_schools),na.rm=TRUE)
            n_dummy <- n_dummy + max(0L,length(levels_present)-1L)
          }
          if (!nzchar(failure)) {
            factor_vars <- vv[vapply(slice[vv],is.factor,logical(1))]
            explicit_contrasts <- lapply(slice[factor_vars],function(z)
              stats::contr.treatment(levels(z),base=1L))
            mm <- tryCatch(stats::model.matrix(form,data=slice,
                                               contrasts.arg=explicit_contrasts),
                           error=function(e) { failure <<- conditionMessage(e); NULL })
            if(!is.null(mm)) {
              expanded <- ncol(mm)
              expanded_term_rows[[key]] <- data.frame(
                scenario=id,outcome=dom,
                expanded_column=colnames(mm),
                source_term_index=as.integer(attr(mm,'assign')),
                is_intercept=as.integer(attr(mm,'assign'))==0L,
                status='UNFITTED_MODEL_MATRIX_COLUMN',
                stringsAsFactors=FALSE)
              rank <- qr(mm,tol=1e-7)$rank
              if(rank<ncol(mm)) failure <- 'Rank deficient: at least one linear dependency'
              if(ncol(mm)>2L && rank==ncol(mm)) {
                X <- mm[,-1L,drop=FALSE]
                standard_deviations <- apply(X,2L,stats::sd)
                if(any(!is.finite(standard_deviations) | standard_deviations==0)) {
                  failure <- 'Non-varying expanded column'
                } else {
                  XS <- sweep(sweep(X,2L,colMeans(X),'-'),2L,standard_deviations,'/')
                  R <- crossprod(XS)/(nrow(XS)-1L)
                  eigenvalues <- eigen(R,symmetric=TRUE,only.values=TRUE)$values
                  if(any(eigenvalues<=0)) failure <- 'Non-positive transformed correlation matrix'
                  else {
                    condition <- sqrt(max(eigenvalues)/min(eigenvalues))
                    inv <- tryCatch(solve(R),error=function(e) NULL)
                    if(!is.null(inv)) max_vif <- max(diag(inv))
                  }
                }
              } else if(ncol(mm)==2L && rank==2L) {
                condition <- 1; max_vif <- 1
              }
            }
          }
        }
        if(nzchar(failure)) abort('Script 07 model-matrix failure for ',key,': ',failure)
        school_counts <- table(sch[m])
        per_school_rows[[key]] <- data.frame(
          scenario=id,outcome=dom,school_id=names(school_counts),
          n_eligible_students=as.integer(school_counts),
          final_student_weight_sum=vapply(names(school_counts),function(k)
            sum(dat$W_FSTUWT[m & sch==k]),numeric(1)),
          singleton_school=as.integer(school_counts)==1L,
          status='DESCRIPTIVE_SCHOOL_SUPPORT_NOT_HLM_APPROVAL',
          stringsAsFactors=FALSE)
        model_preflights[[key]] <- data.frame(scenario=id,outcome=dom,
                                              approved_role=unname(roles[id]),n_source_predictors=length(vv),
                                              n_model_matrix_columns=expanded,rank=rank,
                                              full_rank=rank==expanded,
                                              n_students_eligible=n,n_schools_eligible=scn,
                                              pct_students_retained=100*n/nrow(dat),
                                              pct_final_weight_mass_retained=100*sum(dat$W_FSTUWT[m])/sum(dat$W_FSTUWT),
                                              min_students_per_eligible_school=min(table(sch[m])),
                                              min_factor_category_schools=factor_lowest_schools,
                                              scaled_condition_number=condition,
                                              max_expanded_column_vif=max_vif,
                                              review_high_vif=is.finite(max_vif)&&max_vif>flag_max_expanded_vif,
                                              review_low_sample=n/nrow(dat)<flag_min_student_retention,
                                              formula_rhs=paste(vv,collapse=' + '),
                                              no_achievement_regression_fitted=TRUE,stringsAsFactors=FALSE)
        model_catalogue[[key]] <- data.frame(
          scenario=id,outcome=dom,approved_role=unname(roles[id]),
          source_variables=paste(vv,collapse=';'),
          formula_template=paste0('PV1',dom,' ~ ',paste(vv,collapse=' + ')),
          important='Requires temporary transformed data: NOT raw-source formula',
          n_students_eligible=n,n_schools_eligible=scn,
          status='FORMULA_AND_SAMPLE_PREFLIGHT_ONLY',stringsAsFactors=FALSE)
        for(v in vv) {
          z <- dd[[v]]
          varmiss <- if(is.numeric(z)) !is.finite(z) else is.na(z)
          sm <- stage2_script07_source_masks(dat[[v]])
          missing_rows[[length(missing_rows)+1L]] <- data.frame(
            scenario=id,outcome=dom,variable=v,
            n_source_system_NA=sum(sm$na),
            n_source_valid_skip=sum(sm$valid),
            n_source_random_skip=sum(sm$random),
            n_source_other_nonresponse=sum(sm$other),
            n_source_not_applicable_retained=sum(sm$not_applicable),
            n_unavailable_source_overall=sum(varmiss),
            n_unavailable_in_otherwise_complete_peers=sum(varmiss &
                                                            Reduce('&',lapply(setdiff(vv,v),function(other) {
                                                              xx <- dd[[other]]
                                                              if(is.numeric(xx)) is.finite(xx) else !is.na(xx)
                                                            }))),stringsAsFactors=FALSE)
        }
      }
    }
    model_df <- do.call(rbind,model_catalogue)
    diag_df <- do.call(rbind,model_preflights)
    csv_out(model_df,'06_APPROVED_MODEL_FORMULA_CATALOGUE.csv')
    csv_out(diag_df,'07_MODEL_SPECIFIC_SAMPLE_AND_MATRIX_PREFLIGHT.csv')
    csv_out(do.call(rbind,missing_rows),'08_PREDICTOR_UNAVAILABILITY_BY_MODEL.csv')
    factors_df <- if(length(factor_rows)) do.call(rbind,factor_rows) else data.frame()
    csv_out(factors_df,'09_FACTOR_REFERENCE_AND_CATEGORY_SUPPORT.csv')
    csv_out(do.call(rbind,expanded_term_rows),
            '18_EXPANDED_DESIGN_MATRIX_TERMS.csv')
    csv_out(do.call(rbind,per_school_rows),
            '19_MODEL_SPECIFIC_SCHOOL_SUPPORT.csv')
    
    # ---- 5. Comparison-specific intersections and exact Boolean masks ----
    comparison_groups <- list(
      baseline_school_scale=c('B0_student_background','B1_background_school_scale'),
      in_school_feedback=c('I1_in_school_core','I2_in_school_plus_feedback'),
      out_school_information=c('O1_out_of_school_core','O2_out_of_school_plus_information'),
      combined_feedback=c('C1_combined_ict_core','C2_combined_plus_feedback'),
      combined_dispositions=c('C1_combined_ict_core','L1_combined_plus_dispositions'),
      dispositions_instruction=c('L1_combined_plus_dispositions','L2_combined_plus_instruction'),
      combined_all_three=c('C1_combined_ict_core','L1_combined_plus_dispositions',
                           'L2_combined_plus_instruction'),
      math_staffing=c('M1_math_exposure_reasoning','M2_math_school_staffing'),
      school_disadvantage=c('C1_combined_ict_core','K1_school_soc_context'),
      school_resource_climate=c('C1_combined_ict_core','K2_school_resource_context'),
      ICT_school_quality_vs_availability=c('I1_in_school_core',
                                           'A2_school_availability_instead_of_quality'),
      ICT_home_resources_vs_availability=c('O1_out_of_school_core',
                                           'A3_home_ict_availability'),
      school_RATCMP2_sensitivity=c('I1_in_school_core','A4_rATCMP2_reconstruction'),
      school_RATCMP1_sensitivity=c('I1_in_school_core','A5_school_computer_availability'),
      primary_context_descriptive_comparison=c('I1_in_school_core','O1_out_of_school_core',
                                               'C1_combined_ict_core'),
      full_I1_O1_union_nested_block=c('B1_background_school_scale',
                                      'I1_in_school_core','O1_out_of_school_core','U1_complete_in_out_union'))
    common_masks <- list(); group_rows <- list()
    for (gid in names(comparison_groups)) {
      ss <- comparison_groups[[gid]]
      shared <- Reduce(intersect,lapply(ss,function(s) models[[s]]$allowed_outcomes))
      for (dom in shared) {
        ids2 <- paste(ss,dom,sep='__')
        m <- Reduce('&',masks[ids2])
        common_masks[[paste(gid,dom,sep='__')]] <- m
        group_rows[[length(group_rows)+1L]] <- data.frame(
          comparison=gid,outcome=dom,model_ids=paste(ss,collapse=';'),
          n_common_students=sum(m),n_common_schools=length(unique(sch[m])),
          common_sample_weight_mass_pct=100*sum(dat$W_FSTUWT[m])/sum(dat$W_FSTUWT),
          same_sample_required=TRUE,
          nested_block_test=identical(gid,'full_I1_O1_union_nested_block'),
          caution=if(gid=='primary_context_descriptive_comparison')
            'I1/O1/C1 are not a nested sequence; comparison requires construct-sensitive interpretation'
          else if(gid=='full_I1_O1_union_nested_block')
            'Use ONE common sample for B1/I1/O1/U1; compare both addition orders'
          else 'Use a shared sample for every paired coefficient/model comparison',
          stringsAsFactors=FALSE)
      }
    }
    csv_out(do.call(rbind,group_rows),'10_MATCHED_SAMPLE_COMPARISON_CATALOGUE.csv')
    
    # G15 alternatives A2/A3 are one-to-one substitutions. A4/A5 are NOT:
    # they each remove two school ICT constructs while adding one alternative.
    sensitivity_parent <- c(
      A2_school_availability_instead_of_quality='I1_in_school_core',
      A3_home_ict_availability='O1_out_of_school_core',
      A4_rATCMP2_reconstruction='I1_in_school_core',
      A5_school_computer_availability='I1_in_school_core')
    delta_rows <- lapply(names(sensitivity_parent),function(alternative) {
      parent <- unname(sensitivity_parent[alternative])
      removed <- setdiff(source_sets[[parent]],source_sets[[alternative]])
      added <- setdiff(source_sets[[alternative]],source_sets[[parent]])
      one_to_one <- length(removed)==1L && length(added)==1L
      data.frame(parent=parent,alternative=alternative,
                 removed_source_variables=paste(removed,collapse=';'),
                 added_source_variables=paste(added,collapse=';'),
                 n_removed=length(removed),n_added=length(added),
                 strict_one_to_one_substitution=one_to_one,
                 interpretation=if(one_to_one)
                   'Matched-sample alternative construct operationalisation; not equivalent constructs'
                 else 'Changed multiple school covariates: NOT a one-variable substitution or controlled contrast',
                 status='PRE_ESTIMATION_SPECIFICATION_DIFFERENCE_ONLY',
                 stringsAsFactors=FALSE)
    })
    delta_df <- do.call(rbind,delta_rows)
    check(all(delta_df$strict_one_to_one_substitution[1:2]) &&
            !any(delta_df$strict_one_to_one_substitution[3:4]),
          'G15_A2_A3_one_to_one_A4_A5_multiple_term_changes')
    csv_out(delta_df,'21_G15_MEASUREMENT_ALTERNATIVE_TERM_DELTAS.csv')
    
    # A model can pass its own preflight but fail on the matched comparison
    # sample because a factor reference vanishes or the matrix loses rank.
    # Audit all comparison/model/outcome combinations before handoff.
    matched_rows <- list()
    for (group_name in names(comparison_groups)) {
      members <- comparison_groups[[group_name]]
      domains <- Reduce(intersect,lapply(members,function(z)
        models[[z]]$allowed_outcomes))
      for(dom in domains) {
        cm <- common_masks[[paste(group_name,dom,sep='__')]]
        for(model_id in members) {
          vv <- models[[model_id]]$source_variables
          slice <- dd[cm,vv,drop=FALSE]
          message_text <- ''
          for(var in vv[vapply(slice,is.factor,logical(1))]) {
            slice[[var]] <- droplevels(slice[[var]])
            observed_levels <- levels(slice[[var]])
            ref <- coding_table$reference[match(var,coding_table$variable)]
            if(length(observed_levels)<2L)
              message_text <- paste('Too few levels for',var)
            else if(nzchar(ref) && observed_levels[1L]!=ref)
              message_text <- paste('Original approved reference lost:',var)
          }
          mm <- NULL
          if(!nzchar(message_text)) {
            factors <- vv[vapply(slice,is.factor,logical(1))]
            contrasts <- lapply(slice[factors],function(z)
              stats::contr.treatment(levels(z),base=1L))
            mm <- tryCatch(stats::model.matrix(stats::reformulate(vv),
                                               data=slice,contrasts.arg=contrasts),
                           error=function(e) {message_text <<- conditionMessage(e);NULL})
          }
          current_rank <- if(is.null(mm)) NA_integer_ else qr(mm,tol=1e-7)$rank
          nc <- if(is.null(mm)) NA_integer_ else ncol(mm)
          if(!is.null(mm) && current_rank<nc)
            message_text <- 'Matched-sample model matrix is rank deficient'
          matched_rows[[length(matched_rows)+1L]] <- data.frame(
            comparison=group_name,outcome=dom,scenario=model_id,
            n_students=sum(cm),n_schools=length(unique(sch[cm])),
            matrix_columns=nc,matrix_rank=current_rank,
            matched_matrix_pass=!nzchar(message_text),
            issue=message_text,stringsAsFactors=FALSE)
        }
      }
    }
    matched_df <- do.call(rbind,matched_rows)
    csv_out(matched_df,'20_MATCHED_SAMPLE_MATRIX_FEASIBILITY.csv')
    check(all(matched_df$matched_matrix_pass),
          'all_matched_sample_matrices_full_rank_and_references_preserved',
          paste(unique(matched_df$issue[!matched_df$matched_matrix_pass]),collapse='; '))
    
    # ---- 6. Descriptive selection diagnostics (not population inference) --
    full_escs <- as.numeric(dat$stdv_escs_index)
    quant <- stats::quantile(full_escs[is.finite(full_escs)],
                             probs=(0:5)/5,na.rm=TRUE,type=7)
    escs_group <- cut(full_escs,breaks=unique(quant),include.lowest=TRUE,
                      labels=FALSE)
    gender <- as.character(prepared[['st_student_gender']])
    groups <- list(Gender=gender,ESCS_unweighted_quantile=as.character(escs_group))
    sample_selection <- list()
    for (key in names(masks)) {
      m <- masks[[key]]
      for (nm in names(groups)) {
        g <- groups[[nm]]
        for (lev in sort(unique(g[!is.na(g)]))) {
          sel <- !is.na(g) & g==lev
          if(sum(sel)==0L) next
          sample_selection[[length(sample_selection)+1L]] <- data.frame(
            model_outcome=key,group=nm,group_value=lev,
            n_original=sum(sel),n_retained=sum(sel & m),
            retention_pct=100*sum(sel&m)/sum(sel),
            original_weight_mass=sum(dat$W_FSTUWT[sel]),
            retained_weight_mass=sum(dat$W_FSTUWT[sel&m]),
            within_group_weight_mass_retained_pct=100*sum(dat$W_FSTUWT[sel&m])/
              sum(dat$W_FSTUWT[sel]),
            n_schools_retained=length(unique(sch[sel&m])),
            status='DESCRIPTIVE_SELECTION_DIAGNOSTIC_NOT_WEIGHTED_INFERENCE',
            stringsAsFactors=FALSE)
        }
      }
    }
    csv_out(do.call(rbind,sample_selection),
            '11_SAMPLE_RETENTION_BY_ESCS_AND_GENDER.csv')
    
    # ---- 7. HLM and moderation: planning-only and separate validation -----
    moderation <- data.frame(
      hypothesis=c('H1','H2','H3','H4','H5'),
      lower_term=c('stdv_escs_index','stdv_escs_index','stdv_escs_index',
                   'stdv_escs_index','icdv_ict_use_subject_lessons'),
      moderator=c('stdv_work_for_pay','st_digital_learning_weekend_hours',
                  'st_total_homework_time_all_subjects','icdv_ict_self_efficacy',
                  'scdv_digital_learning_preparedness'),
      priority=c('primary_student','primary_student','secondary_sensitivity',
                 'primary_student','conditional_cross_level_HLM'),
      coding_warning=c('WORKPAY has ordered frequency categories; verify support',
                       'Nine-category nominal factor: joint 8-df interaction expected',
                       'Homework hours are ordinal categories; may reflect prior achievement',
                       'Continuous ICT self-efficacy: justify centering',
                       'Requires validated two-level HLM weights and centering'),
      status='PLANNED_ONLY_NOT_VALIDATED_FOR_ESTIMATION',
      stringsAsFactors=FALSE)
    check(all(moderation$lower_term %in% names(dat)) &&
            all(moderation$moderator %in% names(dat)),
          'moderation_hypothesis_variables_present')
    csv_out(moderation,'12_MODERATION_HYPOTHESES_DEFERRED_IMPLEMENTATION.csv')
    hlm <- data.frame(
      archived_scenario=c('H1_hlm_student_and_school_scale',
                          'H2_hlm_school_ict_context'),
      approved_status='CONDITIONAL_HLM_ARCHITECTURE_ONLY',
      prerequisites='two-level weights, school-mean ESCS composition, centering, school/sample support, ten PV pooling and model-based uncertainty',
      not_a_design_based_regression_replacement=TRUE,stringsAsFactors=FALSE)
    csv_out(hlm,'13_HLM_TWO_LEVEL_WEIGHTING_AND_COMPOSITION_GATE.csv')
    
    # ---- 8. Explicit unresolved gates; end-of-run input integrity ----------
    review_flags <- c(
      paste('Source-extreme items requiring review:',
            sum(prompts_df$status=='REQUIRES_SOURCE_REVIEW')),
      paste('Model-outcome VIF flags:',sum(diag_df$review_high_vif)),
      paste('Model-outcome low-retention flags:',sum(diag_df$review_low_sample)),
      paste('Factor category support flags:',
            if(nrow(factors_df)>0) sum(factors_df$category_review_flag) else 0L),
      'Planned transformations require observed-achievement functional-form sensitivity, not inference at Script 07.',
      'Substantive PISA regressions may begin ONLY after review of this audit and separate estimation-script validation.',
      'HLM two-level weights, centering, school composition, and cross-level interactions remain UNVALIDATED.',
      'Moderation-specific ordered-factor and pooled joint-test implementation remain UNVALIDATED.',
      'Model-specific replicate-weight and all-PV estimation with categorical terms remain to be tested.',
      'A4/A5 alter multiple school covariates and are not one-to-one I1 replacements.',
      'No participant deletion, imputation, survey weight renormalisation, final model selection or regression was performed.')
    csv_out(data.frame(check=c('all_16_researcher_decisions_approved',
                               'Script06_15_integrity_PASSED',
                               'G04_86_benchmark_checks_PASSED',
                               'transformed_model_matrices_full_rank',
                               'exact_common_sample_masks_built',
                               'matched_sample_matrices_validated',
                               'substantive_regressions_authorised',
                               'HLM_two_level_weighting_validated',
                               'moderation_pooled_joint_tests_validated'),
                       status=c('PASS','PASS','PASS',
                                if(all(diag_df$full_rank)) 'PASS' else 'FAIL',
                                'PASS','PASS','NOT_AUTHORISED','PENDING','PENDING'),
                       stringsAsFactors=FALSE),
            '14_PRE_ESTIMATION_APPROVAL_AND_VALIDATION_GATES.csv')
    
    # Store only source row keys and Boolean masks, NOT outcome or score data.
    rds_out(list(version='script07_v1_2',
                 source_rds_path=data_rds,source_rds_md5=expected_data_md5,
                 mapping_md5=expected_mapping_md5,
                 approval_register_md5=unname(begin_hash['specification_register']),
                 archived_script06_dir=script06_run,
                 student_id=sid,school_id=sch,
                 formulas=models,
                 model_masks=masks,common_sample_masks=common_masks,
                 comparison_groups=comparison_groups,
                 sensitivity_alternative_deltas=delta_df,
                 masks_are_in_original_v21_row_order=TRUE,
                 no_regressions_fitted=TRUE,
                 final_inference_authorised=FALSE),
            '15_DESIGN_READY_MODEL_CATALOGUE_AND_SAMPLE_MASKS_NOT_ESTIMATES.rds')
    
    end_hash <- vapply(source_paths,md5,character(1))
    check(identical(begin_hash,end_hash), 'authoritative_sources_unchanged_during_run')
    source_manifest$md5_at_end <- unname(end_hash)
    source_manifest$unchanged <- begin_hash==end_hash
    csv_out(source_manifest,'16_SOURCE_MANIFEST_UNCHANGED.csv')
    txt_out(c(
      'Stage 2 Script 07: SPECIFICATION IMPLEMENTATION / PRE-ESTIMATION AUDIT',
      'STATUS: COMPLETE; REQUIRES RESEARCHER REVIEW BEFORE ACHIEVEMENT REGRESSION',
      paste('Dataset:',data_rds,'MD5',expected_data_md5),
      paste('Canonical mapping MD5:',expected_mapping_md5),
      paste('Approved model source-scenarios:',length(roles)),
      paste('Model-outcome preflights:',nrow(diag_df)),
      paste('Common-sample comparison rows:',length(group_rows)),
      paste('Matched-sample model matrix checks:',nrow(matched_df),'passed'),
      'A2/A3 are single-variable measurement alternatives; A4/A5 alter multiple school terms.',
      'C1 is NOT a nested union of I1 and O1.',
      'U1 is the separate complete I1+O1 union for matched-sample block comparisons.',
      'Grade A1 is held; H1/H2 are HLM architecture screens only.',
      paste('G04 external benchmark checks:',nrow(g04checks),'PASS; numeric comparisons:',nrow(g04numeric)),
      'No regression models, interactions, population estimates or PV pooling were estimated.',
      'IMPORTANT OPEN GATES:',review_flags,
      paste('All outputs:',out)
    ),'17_RUN_SUMMARY_AND_OUTSTANDING_GATES.txt')
    list(output_dir=out,n_scenarios=length(roles),
         n_model_outcomes=nrow(diag_df),
         n_common_samples=length(group_rows),
         n_source_review_prompts=sum(prompts_df$status=='REQUIRES_SOURCE_REVIEW'),
         n_vif_prompts=sum(diag_df$review_high_vif),
         status='COMPLETE_PENDING_FINAL_PRE_ESTIMATION_REVIEW')
  },error=function(e) {
    note <- paste('Script 07 STOPPED; no regression fitted.',
                  conditionMessage(e),sep='\n')
    writeLines(note,file.path(out,'99_FAILURE_REASON.txt'))
    stop(note,call.=FALSE)
  })
  cat('\nSTAGE 2 SCRIPT 07 COMPLETE — PRE-ESTIMATION AUDIT\n',
      'Model-outcome preflights: ',result$n_model_outcomes,'\n',
      'Common-sample comparisons: ',result$n_common_samples,'\n',
      'Source-value review prompts: ',result$n_source_review_prompts,'\n',
      'Expanded-VIF review prompts: ',result$n_vif_prompts,'\n',
      'Status: ',result$status,'\n',
      'Output directory: ',result$output_dir,'\n',sep='')
  invisible(result)
}


# Later estimation scripts MAY use this loader *after* Script 07 passes audit
# and the researcher approves the resulting executable specifications. It
# reconstructs exactly the same temporary G10 coding without editing the RDS.
# This loader performs no regressions and does not remove missing observations
# except when a requested validated model mask is explicitly applied.
stage2_script07_load_validated_handoff <- function(
    run_dir,
    data_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2_1.rds',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    specification_csv = 'data/private/metadata/2022/stage2_script06_specification_decisions.csv') {
  stop_if <- function(b,msg) if(isTRUE(b)) stop(msg,call.=FALSE)
  f <- file.path(run_dir,'15_DESIGN_READY_MODEL_CATALOGUE_AND_SAMPLE_MASKS_NOT_ESTIMATES.rds')
  stop_if(!file.exists(f),paste('Missing audited Script 07 handoff RDS:',f))
  handoff <- readRDS(f)
  md5 <- function(p) {
    stop_if(!file.exists(p),paste('Missing canonical source:',p))
    unname(tools::md5sum(p))
  }
  stop_if(!identical(md5(data_rds),handoff$source_rds_md5),
          'Dataset checksum changed since Script 07; do not reuse masks.')
  stop_if(!identical(md5(mapping_csv),handoff$mapping_md5),
          'Mapping checksum changed since Script 07.')
  stop_if(!identical(md5(specification_csv),handoff$approval_register_md5),
          'Specification-register checksum changed since Script 07.')
  n <- file.info(mapping_csv)$size
  b <- readBin(mapping_csv,'raw',n=as.integer(n))
  txt <- rawToChar(b)
  Encoding(txt) <- 'UTF-8'
  stop_if(!isTRUE(validUTF8(txt)),'Current mapping is not valid UTF-8.')
  txt <- sub('^\ufeff','',txt,useBytes=TRUE)
  txt <- gsub('\r\n','\n',txt,fixed=TRUE,useBytes=TRUE)
  txt <- gsub('\r',' ',txt,fixed=TRUE,useBytes=TRUE)
  mapping <- utils::read.csv(text=txt,check.names=FALSE,stringsAsFactors=FALSE,
                             na.strings=character(),fill=FALSE)
  dat <- readRDS(data_rds)
  stop_if(!identical(as.character(dat$student_id),handoff$student_id),
          'Student ID sequence differs from approved row-order masks.')
  stop_if(!identical(as.character(dat$school_id),handoff$school_id),
          'School ID sequence differs from approved row-order masks.')
  used <- unique(unlist(lapply(handoff$formulas,function(z) z$source_variables),
                        use.names=FALSE))
  v <- stage2_script07_prepare_analysis_view(dat,used,mapping)
  stop_if(!identical(handoff$version,'script07_v1_2'),
          'Only the validated Script 07 v1.2 handoff can be loaded.')
  stop_if(length(handoff$model_masks)==0L ||
            anyDuplicated(names(handoff$model_masks)),
          'Invalid or duplicate model-specific mask keys.')
  stop_if(length(handoff$common_sample_masks)==0L ||
            anyDuplicated(names(handoff$common_sample_masks)) ||
            !is.list(handoff$comparison_groups),
          'Invalid saved matched-comparison metadata.')
  # Independently reconstruct each saved Boolean mask from the same audited
  # dataset and coding. The masks are never trusted merely because the RDS exists.
  valid_design <- is.finite(dat$W_FSTUWT) & dat$W_FSTUWT>0 &
    Reduce('&',lapply(dat[paste0('W_FSTURWT',1:80)],function(x)
      is.finite(x) & x>=0))
  valid_pv <- lapply(c('MATH','READ','SCIE'),function(dom)
    Reduce('&',lapply(dat[paste0('PV',1:10,dom)],is.finite)))
  names(valid_pv) <- c('MATH','READ','SCIE')
  check_observed <- function(x) if(is.numeric(x)) is.finite(x) else !is.na(x)
  for(key in names(handoff$model_masks)) {
    div <- strsplit(key,'__',fixed=TRUE)[[1L]]
    stop_if(length(div)!=2L || !(div[2L] %in% names(valid_pv)) ||
              is.null(handoff$formulas[[div[1L]]]),
            paste('Invalid model-outcome mask key:',key))
    vars <- handoff$formulas[[div[1L]]]$source_variables
    rebuilt <- valid_design & valid_pv[[div[2L]]] &
      Reduce('&',lapply(v$data[vars],check_observed))
    stop_if(!identical(unname(rebuilt),unname(handoff$model_masks[[key]])),
            paste('Model-specific mask fails independent reconstruction:',key))
  }
  for(key in names(handoff$common_sample_masks)) {
    div <- strsplit(key,'__',fixed=TRUE)[[1L]]
    stop_if(length(div)!=2L || is.null(handoff$comparison_groups[[div[1L]]]),
            paste('Invalid matched-comparison mask key:',key))
    ids <- paste(handoff$comparison_groups[[div[1L]]],div[2L],sep='__')
    stop_if(any(!ids %in% names(handoff$model_masks)),
            paste('Missing component of matched comparison:',key))
    rebuilt <- Reduce('&',handoff$model_masks[ids])
    stop_if(!identical(unname(rebuilt),
                       unname(handoff$common_sample_masks[[key]])),
            paste('Matched-comparison mask fails reconstruction:',key))
  }
  for (nm in names(handoff$formulas)) {
    vv <- handoff$formulas[[nm]]$source_variables
    check_rules <- v$coding_table$coding_rule[match(vv,v$coding_table$variable)]
    stop_if(!identical(unname(check_rules),unname(handoff$formulas[[nm]]$term_rules)),
            paste('G10 coding rules changed for',nm))
  }
  core <- c('student_id','school_id','W_FSTUWT',paste0('W_FSTURWT',1:80),
            unlist(lapply(c('MATH','READ','SCIE'),
                          function(dom) paste0('PV',1:10,dom)),use.names=FALSE))
  frame <- cbind(dat[,core,drop=FALSE],
                 as.data.frame(v$data,stringsAsFactors=FALSE,check.names=FALSE))
  list(specifications=handoff,analysis_view=frame,
       coding_audit=v$coding_table,regressions_authorised=FALSE)
}

# Recover a model-specific or comparison-specific PREVALIDATED analytic frame.
# Mask row-order MUST match the approved source RDS; no implicit omits.
stage2_script07_extract_model_frame <- function(bundle, model, outcome,
                                                comparison=NULL) {
  stopifnot(is.list(bundle), outcome %in% c('MATH','READ','SCIE'))
  key <- paste(model,outcome,sep='__')
  m <- bundle$specifications$model_masks[[key]]
  if (is.null(m)) stop('No approved scenario-outcome mask: ',key,call.=FALSE)
  if(!is.null(comparison)) {
    cm <- bundle$specifications$common_sample_masks[[paste(comparison,outcome,sep='__')]]
    if(is.null(cm)) stop('Unknown common-sample group: ',comparison,call.=FALSE)
    members <- bundle$specifications$comparison_groups[[comparison]]
    if(is.null(members) || !model %in% members)
      stop('Requested model is not a member of comparison: ',comparison,
           call.=FALSE)
    if(any(cm & !m)) stop('Comparison mask is not a subset of the model mask.')
    m <- cm
  }
  vv <- bundle$specifications$formulas[[model]]$source_variables
  pvs <- paste0('PV',1:10,outcome)
  core <- c('student_id','school_id','W_FSTUWT',paste0('W_FSTURWT',1:80),pvs)
  z <- bundle$analysis_view[m,c(core,vv),drop=FALSE]
  for (nm in vv) if(is.factor(z[[nm]])) {
    z[[nm]] <- droplevels(z[[nm]])
    if(nlevels(z[[nm]])<2L) stop('Factor lost its contrast in supplied mask: ',nm)
    reference <- bundle$coding_audit$reference[
      match(nm,bundle$coding_audit$variable)]
    if(nzchar(reference) && levels(z[[nm]])[1L]!=reference)
      stop('Approved factor reference lost in extracted frame: ',nm,
           call.=FALSE)
    stats::contrasts(z[[nm]]) <- stats::contr.treatment(levels(z[[nm]]),base=1L)
  }
  z
}

# Safe auto-run when sourced; define RUN_SCRIPT07_AUTOMATICALLY <- FALSE to defer.
if (!exists('RUN_SCRIPT07_AUTOMATICALLY', inherits=FALSE) ||
    isTRUE(RUN_SCRIPT07_AUTOMATICALLY)) {
  script07_results <- run_stage2_script07()
}
