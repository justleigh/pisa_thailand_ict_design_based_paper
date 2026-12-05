# =============================================================================
# 02_model_readiness_and_missingness_audit.R (Stage 2 v2.1 verification)
# PISA 2022 Thailand | Paper 2 / Stage 2 | READ-ONLY READINESS + MISSINGNESS
# =============================================================================
# PURPOSE
#   Verify the accepted Stage 2 v2 dataset and approved candidate inventory;
#   audit genuine system NA, explicitly labelled valid_skip / random_skip,
#   other explicitly labelled nonresponse, raw codes requiring verification,
#   and model-specific analytical availability. NEVER impute, drop rows,
#   redefine routed variables, or rewrite the Stage 2 prepared dataset.
#
# EVIDENCE BASIS
#   - PhD RMarkdown May 2026: section 5.3.3 reviewed variables >=20%
#     missingness and retained selected context-relevant measures; subsequent
#     targeted work reviewed certain variables at >5%. These are project review
#     conventions, NOT universal OECD imputation instructions.
#   - PISA 2022: ten achievement plausible values per domain, final student
#     weight and 80 replicate weights are retained for later inference.
#   - STROBE and TARMOS: report missingness, joint completeness, observed
#     differences and sensitivity concerns; this script DOES NOT estimate MAR,
#     MCAR or MNAR, and does not fit inferential models.
#
# IMPORTANT DISTINCTIONS
#   (1) pct_system_na: ordinary is.na() only.
#   (2) pct_skip: literal labelled questionnaire skips, NOT counted in (1).
#   (3) pct_strict_unavailable: NA + labelled skips + other labelled nonresponse.
#       A conservative screening mask, NOT an automatic model exclusion rule.
#   (4) 95/97/98/99 in numeric/raw variables are only CODEBOOK REVIEW flags.
#       Never globally reclassify these as missing: values can be legitimate.
#   (5) Student weight is used for descriptive sample coverage only; it is NOT
#       a valid design-based significance test or variance estimate.
#   (6) Block-wide complete records are DIAGNOSTIC UPPER-BOUND SCREENING,
#       not a suggested regression with every candidate in the block.
#   (7) School-level missingness uses 279 DISTINCT schools (unweighted), not
#       duplicated student rows. No school weights are invented.
#
# RUN from project root:
#     source('scripts/2022/inferential_modelling/02_inferential_missingness_audit.R')
# or adapt the source path and call run_inferential_missingness_audit().
#
# SCRIPT 01 LINKAGE
#   The accepted v2 .rds MUST match a completed 28/28-PASS Script 01 v2.1
#   verification run, by dataset AND mapping MD5. This script never rebuilds
#   or overwrites the accepted Stage 2 .rds.
#
# SCOPE
#   This remains a model-readiness and missingness audit. RF synthesis handoff
#   is Script 03; substantive predictor selection and regression formula
#   specification are later stages. No claim of MCAR/MAR/MNAR is made.
# Optional researcher-defined specifications CSV columns:
#     model_id,predictor,outcome
# Each model_id may have multiple predictor rows. Outcome: MATH/READ/SCIE.
# No candidate is automatically selected or excluded.
# =============================================================================

run_inferential_missingness_audit <- function(
    data_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2.rds',
    candidate_csv = 'data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    output_root = 'output/private/inferential_modeling/2022/stage2_missingness_audit_v2',
    model_specs_csv = NULL,
    review_thresholds = c(5, 20),
    expected_n = 8096L,
    expected_ncol = 1099L,
    expected_schools = 279L,
    max_pair_rows = 150L,
    script01_audit_root = 'output/private/inferential_modeling/2022/stage2_dataset_preparation',
    require_verified_script01 = TRUE,
    decision_register_csv = 'data/private/metadata/2022/stage2_missingness_decision_register.csv',
    expected_candidate_n = 274L,
    expected_absent_candidate = 'stdv_perseverance_agreement_self'
) {
  fail <- function(message) stop(message, call. = FALSE)
  check_file <- function(p, description) {
    if (is.null(p) || !file.exists(p)) fail(paste('Missing', description, ':', p))
  }
  check_file(data_rds, 'Stage 2 .rds')
  check_file(candidate_csv, 'approved 274-candidate block inventory')
  check_file(mapping_csv, 'canonical variable mapping')
  if (!is.null(model_specs_csv)) check_file(model_specs_csv, 'optional model specification')
  # Register is optional for first-time users, but a configured path must never
  # be altered. Its absence is explicitly recorded as REVIEW, not as approval.
  register_present <- !is.null(decision_register_csv) && file.exists(decision_register_csv)
  if (!is.null(decision_register_csv) && !register_present) {
    warning('Researcher decision register unavailable at configured path: ',
            decision_register_csv, '\nDecisions will NOT be inferred from blank audit output.',
            call. = FALSE)
  }
  if (length(review_thresholds) != 2L || any(!is.finite(review_thresholds)) ||
      review_thresholds[1] <= 0 || review_thresholds[1] >= review_thresholds[2] ||
      review_thresholds[2] > 100) fail('Set two ordered review thresholds between 0 and 100')
  
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  run_dir <- file.path(output_root,
                       paste0('run_', format(Sys.time(), '%Y%m%d_%H%M%S'), '_pid', Sys.getpid()))
  if (dir.exists(run_dir)) fail('Refusing to reuse a run directory')
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(data, filename) {
    utils::write.csv(data, file.path(run_dir, filename), row.names = FALSE,
                     na = '', fileEncoding = 'UTF-8')
  }
  pct <- function(a, b) if (b > 0) 100 * a / b else NA_real_
  nfmt <- function(x) ifelse(is.na(x), 'NA', format(x, big.mark = ',', scientific = FALSE))
  checks <- list()
  add_check <- function(name, status, details) {
    checks[[length(checks) + 1L]] <<- data.frame(
      check = name, status = status, details = as.character(details),
      stringsAsFactors = FALSE)
    if (identical(status, 'FAIL')) {
      write_csv(do.call(rbind, checks), '16_audit_checks.csv')
      fail(paste('AUDIT STOP:', name, details))
    }
  }
  
  # Read-only source inputs; record MD5 before and after.
  input_paths <- c(data_rds, candidate_csv, mapping_csv)
  if (!is.null(model_specs_csv)) input_paths <- c(input_paths, model_specs_csv)
  if (register_present) input_paths <- c(input_paths, decision_register_csv)
  before_md5 <- unname(tools::md5sum(input_paths))
  df <- readRDS(data_rds)
  cand <- utils::read.csv(candidate_csv, stringsAsFactors = FALSE,
                          check.names = FALSE, na.strings = c('', 'NA'))
  map <- utils::read.csv(mapping_csv, stringsAsFactors = FALSE,
                         check.names = FALSE, na.strings = c('', 'NA'))
  if (!is.data.frame(df) || anyDuplicated(names(df)))
    fail('Stage 2 RDS must be a data.frame with unique variable names')
  required_cand <- c('cleaned_variable', 'original_pisa_code', 'measurement_level',
                     'learning_context', 'approved_working_primary_block')
  if (!all(required_cand %in% names(cand))) fail('Candidate file missing required columns')
  if (!all(c('renamed_variable', 'original_variable_name') %in% names(map)))
    fail('Mapping file missing required columns')
  if (anyDuplicated(cand$cleaned_variable) || anyNA(cand$cleaned_variable) ||
      any(!nzchar(trimws(as.character(cand$cleaned_variable)))))
    fail('Candidate variable inventory has duplicate, blank or missing names')
  
  # -------------------------------------------------------------------------
  # Reconcile Script 02 with the actual accepted Script 01 v2.1 verification.
  # Do NOT take the newest audit folder blindly; require matching checksums.
  # -------------------------------------------------------------------------
  find_verified_script01 <- function() {
    if (!dir.exists(script01_audit_root)) return(NULL)
    dirs <- list.dirs(script01_audit_root, recursive = FALSE, full.names = TRUE)
    valid <- list()
    for (d in dirs) {
      manifest_file <- file.path(d, '06_provenance_manifest.csv')
      checks_file <- file.path(d, '05_preparation_and_verification_checks.csv')
      if (!file.exists(manifest_file) || !file.exists(checks_file)) next
      m <- tryCatch(utils::read.csv(manifest_file, stringsAsFactors = FALSE),
                    error = function(e) NULL)
      cks <- tryCatch(utils::read.csv(checks_file, stringsAsFactors = FALSE),
                      error = function(e) NULL)
      if (is.null(m) || is.null(cks) ||
          !all(c('key','value') %in% names(m)) ||
          !all(c('check','status') %in% names(cks))) next
      kv <- stats::setNames(as.character(m$value), as.character(m$key))
      accepted_rds_path <- kv[['dataset_rds']]
      path_matches <- !is.null(accepted_rds_path) &&
        file.exists(accepted_rds_path) &&
        identical(normalizePath(accepted_rds_path, winslash='/', mustWork=TRUE),
                  normalizePath(data_rds, winslash='/', mustWork=TRUE))
      md5_matches <- identical(kv[['dataset_rds_md5']], as.character(before_md5[1])) &&
        identical(kv[['mapping_md5']], as.character(before_md5[3]))
      all_checks_pass <- nrow(cks) == 28L &&
        !anyNA(cks$status) && all(cks$status == 'PASS')
      identity_ok <- identical(kv[['script_id']], '01_inferential_dataset_preparation_v2.1') &&
        identical(kv[['output_mode']], 'verify_existing')
      if (isTRUE(path_matches) && isTRUE(md5_matches) &&
          isTRUE(all_checks_pass) && isTRUE(identity_ok)) {
        valid[[d]] <- data.frame(script01_audit_dir=d,
                                 script01_check_count=nrow(cks), script01_all_pass=TRUE,
                                 script01_dataset_md5=kv[['dataset_rds_md5']],
                                 script01_mapping_md5=kv[['mapping_md5']],
                                 stringsAsFactors=FALSE)
      }
    }
    if (!length(valid)) return(NULL)
    all_found <- do.call(rbind, valid)
    all_found[order(all_found$script01_audit_dir, decreasing=TRUE)[1], ,drop=FALSE]
  }
  script01_match <- find_verified_script01()
  linkage <- if (is.null(script01_match)) {
    data.frame(linkage_status='NO_MATCHING_28_PASS_SCRIPT01_AUDIT',
               script01_audit_dir=NA_character_,
               dataset_md5=as.character(before_md5[1]),
               mapping_md5=as.character(before_md5[3]), stringsAsFactors=FALSE)
  } else data.frame(linkage_status='MATCHED_VERIFIED_SCRIPT01_V2_1',
                    script01_audit_dir=script01_match$script01_audit_dir,
                    dataset_md5=as.character(before_md5[1]),
                    mapping_md5=as.character(before_md5[3]),stringsAsFactors=FALSE)
  write_csv(linkage, '18_verified_script01_linkage.csv')
  add_check('script01_28_pass_dataset_and_mapping_md5',
            if (!is.null(script01_match)) 'PASS' else
              if (require_verified_script01) 'FAIL' else 'REVIEW',
            if (!is.null(script01_match)) script01_match$script01_audit_dir else
              'No matching accepted v2.1 Script 01 verification; provide its audit folder')
  
  # -------------------------------------------------------------------------
  # Lock the researcher-approved 274-variable inventory to canonical metadata.
  # No name guessing or automated reassignment of approved blocks/contexts.
  # -------------------------------------------------------------------------
  add_check('candidate_inventory_exact_274',
            if (nrow(cand) == expected_candidate_n) 'PASS' else 'FAIL',
            paste(nrow(cand),'rows versus expected',expected_candidate_n))
  expected_levels <- c('Student level'=139L, 'School level'=135L)
  actual_levels <- table(cand$measurement_level)
  level_ok <- setequal(names(actual_levels), names(expected_levels)) &&
    identical(as.integer(actual_levels[names(expected_levels)]),
              as.integer(expected_levels))
  add_check('approved_measurement_level_counts',
            if (level_ok) 'PASS' else 'FAIL',
            paste(paste(names(actual_levels),actual_levels,sep='='),collapse='; '))
  block_num <- sub('^RF-informed Block ([1-7]):.*$', '\\1',
                   as.character(cand$approved_working_primary_block))
  expected_blocks <- c('1'=28L,'2'=12L,'3'=20L,'4'=5L,
                       '5'=61L,'6'=26L,'7'=122L)
  actual_blocks <- table(block_num)
  block_ok <- setequal(names(actual_blocks),names(expected_blocks)) &&
    identical(as.integer(actual_blocks[names(expected_blocks)]),
              as.integer(expected_blocks))
  add_check('approved_seven_block_counts',
            if (block_ok) 'PASS' else 'FAIL',
            paste(paste(names(actual_blocks),actual_blocks,sep='='),collapse='; '))
  add_check('canonical_mapping_unique_names',
            if (!anyNA(map$renamed_variable) && !anyDuplicated(map$renamed_variable))
              'PASS' else 'FAIL',
            'Canonical renamed variable names must be unique and nonmissing')
  original_match <- match(cand$cleaned_variable, map$renamed_variable)
  mapping_match <- !anyNA(original_match) &&
    all(as.character(cand$original_pisa_code) ==
          as.character(map$original_variable_name[original_match]))
  mapping_reconciliation <- data.frame(
    cleaned_variable=as.character(cand$cleaned_variable),
    inventory_original_code=as.character(cand$original_pisa_code),
    canonical_original_code=as.character(map$original_variable_name[original_match]),
    canonical_name_present=!is.na(original_match),
    exact_code_name_match= !is.na(original_match) &
      as.character(cand$original_pisa_code) ==
      as.character(map$original_variable_name[original_match]),
    stringsAsFactors=FALSE)
  write_csv(mapping_reconciliation,'19_candidate_to_canonical_mapping_parity.csv')
  add_check('all_274_original_code_name_matches',
            if (mapping_match) 'PASS' else 'FAIL',
            paste(sum(mapping_reconciliation$exact_code_name_match),'of',nrow(cand),'match'))
  ic174_idx <- match('icdv_ict_enquiry_learning_self',cand$cleaned_variable)
  ic174_context_ok <- !is.na(ic174_idx) &&
    grepl('cross.context',cand$learning_context[ic174_idx],ignore.case=TRUE) &&
    grepl('Block 3:',cand$approved_working_primary_block[ic174_idx],fixed=TRUE)
  add_check('IC174_approved_cross_context_block3',
            if (ic174_context_ok) 'PASS' else 'FAIL',
            'IC174 must retain approved cross-context classification and Block 3')
  # Historical ST307 hold is an expected absence; no additional absences are.
  absent_names <- setdiff(as.character(cand$cleaned_variable), names(df))
  add_check('expected_one_held_candidate_absent',
            if (setequal(absent_names, expected_absent_candidate) &&
                length(absent_names) == 1L) 'PASS' else 'FAIL',
            paste('Absent:',paste(absent_names,collapse='; ')))
  
  add_check('dataset_rows', if (nrow(df) == expected_n) 'PASS' else 'FAIL',
            paste('Observed', nrow(df), '; expected', expected_n))
  add_check('dataset_columns', if (ncol(df) == expected_ncol) 'PASS' else 'FAIL',
            paste('Observed', ncol(df), '; expected', expected_ncol))
  id_cols <- c('student_id', 'school_id')
  if (!all(id_cols %in% names(df))) fail('Student/school ID columns missing')
  school <- as.character(df$school_id)
  student <- as.character(df$student_id)
  add_check('unique_student_ids',
            if (!anyNA(student) && !anyDuplicated(student)) 'PASS' else 'FAIL',
            paste('Student records:', length(student)))
  add_check('school_ids',
            if (!anyNA(school) && length(unique(school)) == expected_schools) 'PASS' else 'FAIL',
            paste('Distinct schools:', length(unique(school))))
  
  # Design audit: guardrails for later PV / replicate-weight inference.
  design <- list()
  check_design <- function(var, role, validity = 'finite') {
    present <- var %in% names(df)
    typ <- if (present) paste(class(df[[var]]), collapse = '/') else 'ABSENT'
    numeric_type <- present && is.numeric(df[[var]])
    x <- if (numeric_type) df[[var]] else numeric(0)
    n_bad <- if (numeric_type) sum(!is.finite(x) |
                                     (if (validity == 'positive') x <= 0 else
                                       if (validity == 'nonnegative') x < 0 else FALSE)) else NA_integer_
    design[[length(design) + 1L]] <<- data.frame(
      variable = var, role = role, present = present, type = typ,
      n_invalid_or_nonpositive = n_bad,
      min = if (numeric_type && any(is.finite(x))) min(x[is.finite(x)]) else NA_real_,
      max = if (numeric_type && any(is.finite(x))) max(x[is.finite(x)]) else NA_real_,
      stringsAsFactors = FALSE)
  }
  final_w <- 'W_FSTUWT'
  if (!(final_w %in% names(df)) && 'w_fstuwt' %in% names(df)) final_w <- 'w_fstuwt'
  check_design(final_w, 'final_student_weight', validity = 'positive')
  rep_vars <- paste0('W_FSTURWT', seq_len(80))
  if (!all(rep_vars %in% names(df)) &&
      all(tolower(rep_vars) %in% names(df))) rep_vars <- tolower(rep_vars)
  for (v in rep_vars) check_design(v, 'replicate_weight', validity = 'nonnegative')
  pv_vars <- character()
  for (domain in c('MATH', 'READ', 'SCIE')) {
    seq_names <- paste0('PV', seq_len(10), domain)
    pv_vars <- c(pv_vars, seq_names)
    for (v in seq_names) check_design(v, paste0('plausible_value_', domain), validity = 'finite')
  }
  design_df <- do.call(rbind, design)
  write_csv(design_df, '01_pisa_design_validity.csv')
  add_check('design_presence', if (all(design_df$present)) 'PASS' else 'FAIL',
            paste(sum(design_df$present), '/', nrow(design_df), 'required design/PV columns'))
  add_check('design_numeric_types',
            if (all(vapply(c(final_w, rep_vars, pv_vars), function(v) is.numeric(df[[v]]), logical(1)))) 'PASS' else 'FAIL',
            'Final weight, 80 replicate weights, all 30 PVs must be numeric')
  add_check('design_values_finite',
            if (all(design_df$n_invalid_or_nonpositive == 0)) 'PASS' else 'FAIL',
            'All 30 PVs finite; final weight positive; replicate weights finite and nonnegative')
  add_check('replicate_weight_sequence_exact_1_to_80',
            if (length(rep_vars) == 80L &&
                (identical(rep_vars, paste0('W_FSTURWT',1:80)) ||
                 identical(rep_vars, paste0('w_fsturwt',1:80)))) 'PASS' else 'FAIL',
            paste('Confirmed',length(rep_vars),'numbered BRR replicate columns'))
  replicate_sums <- vapply(rep_vars, function(v) sum(df[[v]]), numeric(1))
  add_check('all_80_replicates_positive_total_weight',
            if (all(is.finite(replicate_sums) & replicate_sums > 0)) 'PASS' else 'FAIL',
            paste('Minimum replicate total:',min(replicate_sums)))
  write_csv(data.frame(replicate_weight=rep_vars, total_weight=replicate_sums),
            '20_replicate_weight_total_checks.csv')
  w <- as.numeric(df[[final_w]])
  if (!all(is.finite(w) & w > 0)) fail('Invalid final student weights')
  n <- nrow(df)
  
  # No blanket interpretation of numeric codes as missing: explicit label
  # strings are recognised. Raw 95/97/98/99 are surfaced for codebook review.
  normalise <- function(x) {
    y <- tolower(trimws(as.character(x)))
    y <- gsub('[[:space:]\\-]+', '_', y)
    y
  }
  categorise <- function(x) {
    nr <- length(x)
    if (is.character(x) || is.factor(x)) {
      z <- normalise(x)
    } else {
      z <- rep(NA_character_, nr)
    }
    sys <- is.na(x)
    valid <- !sys & !is.na(z) & z %in% c('valid_skip', 'validskip')
    random <- !sys & !is.na(z) & z %in% c('random_skip', 'randomskip')
    other <- !sys & !is.na(z) & z %in%
      c('invalid', 'invalid_response', 'no_response', 'missing',
        'not_responded', 'no_answer', 'missing_response')
    raw_code <- if (is.numeric(x)) {
      !sys & x %in% c(95, 97, 98, 99)
    } else if (is.character(x) || is.factor(x)) {
      !sys & !is.na(z) & z %in% c('95', '97', '98', '99')
    } else rep(FALSE, nr)
    nonfinite <- if (is.numeric(x)) !sys & !is.finite(x) else rep(FALSE, nr)
    unavailable <- sys | valid | random | other | nonfinite
    list(na = sys, valid = valid, random = random, other = other,
         nonfinite = nonfinite, raw_code = raw_code, unavailable = unavailable)
  }
  
  # Mapping is read-only contextual information; do not alter encoded values.
  meta_index <- match(names(df), map$renamed_variable)
  meta_col <- function(field) {
    if (field %in% names(map)) as.character(map[[field]][meta_index])
    else rep(NA_character_, ncol(df))
  }
  calc_all <- function(v) {
    x <- df[[v]]
    m <- categorise(x)
    n_na <- sum(m$na)
    n_valid <- sum(m$valid)
    n_random <- sum(m$random)
    n_other <- sum(m$other)
    n_bad <- sum(m$unavailable)
    data.frame(variable = v,
               variable_class = paste(class(x), collapse = '/'),
               n_rows = n, n_system_na = n_na, pct_system_na = pct(n_na, n),
               n_valid_skip = n_valid, pct_valid_skip = pct(n_valid, n),
               n_random_skip = n_random, pct_random_skip = pct(n_random, n),
               n_other_labelled_nonresponse = n_other,
               pct_other_labelled_nonresponse = pct(n_other, n),
               n_explicit_skip = n_valid + n_random,
               pct_explicit_skip = pct(n_valid + n_random, n),
               n_nonfinite_numeric = sum(m$nonfinite),
               n_strict_unavailable = n_bad, pct_strict_unavailable = pct(n_bad, n),
               n_strict_available = n - n_bad,
               pct_strict_available = pct(n - n_bad, n),
               weighted_pct_strict_available = pct(sum(w[!m$unavailable]), sum(w)),
               n_raw_95_97_98_99_to_verify = sum(m$raw_code),
               review_band_system_na = if (pct(n_na,n) >= review_thresholds[2]) '>=20% review' else
                 if (pct(n_na,n) >= review_thresholds[1]) '>=5% review' else '<5%',
               stringsAsFactors = FALSE)
  }
  all_audit <- do.call(rbind, lapply(names(df), calc_all))
  all_audit$original_code <- meta_col('original_variable_name')
  all_audit$variable_description <- meta_col('variable_description')
  all_audit$mapping_missing_value_handling <- meta_col('missing_value_handling')
  all_audit$mapping_skip_logic <- meta_col('skip_logic')
  write_csv(all_audit, '02_all_variables_missingness.csv')
  
  # Approved 274-candidate inventory is preserved, including a deliberately
  # unavailable ST307 construct. Do NOT silently drop absent entries.
  candidate_audit <- merge(cand, all_audit, by.x = 'cleaned_variable',
                           by.y = 'variable', all.x = TRUE, sort = FALSE)
  candidate_audit <- candidate_audit[match(cand$cleaned_variable,
                                           candidate_audit$cleaned_variable),,drop=FALSE]
  candidate_audit$present_in_stage2 <- candidate_audit$cleaned_variable %in% names(df)
  candidate_audit$review_reason <- vapply(seq_len(nrow(candidate_audit)), function(i) {
    a <- candidate_audit[i,]
    if (!a$present_in_stage2) return('ABSENT: confirm historical hold or source')
    notes <- character()
    if (a$pct_system_na >= review_thresholds[2]) notes <- c(notes, '>=20% system NA')
    else if (a$pct_system_na >= review_thresholds[1]) notes <- c(notes, '>=5% system NA')
    if (a$n_valid_skip > 0) notes <- c(notes, 'structural skip: conditional routing review')
    if (a$n_random_skip > 0) notes <- c(notes, 'random skip: planned availability review')
    if (a$n_other_labelled_nonresponse > 0) notes <- c(notes, 'other labelled nonresponse')
    if (a$n_nonfinite_numeric > 0) notes <- c(notes, 'nonfinite numeric values')
    if (a$n_raw_95_97_98_99_to_verify > 0) notes <- c(notes, 'raw code 95/97/98/99: verify codebook')
    if (!length(notes)) 'no threshold flag (not an inclusion decision)' else paste(notes, collapse = '; ')
  }, character(1))
  candidate_audit$recommended_review <- ifelse(!candidate_audit$present_in_stage2,
                                               'HOLD/verify source and previous decision',
                                               ifelse(candidate_audit$pct_system_na >= review_thresholds[2] |
                                                        candidate_audit$pct_strict_unavailable >= 20,
                                                      'PRIORITY REVIEW: inspect routing, sampling and complete-case feasibility',
                                                      ifelse(candidate_audit$pct_system_na >= review_thresholds[1] |
                                                               candidate_audit$pct_strict_unavailable >= 5,
                                                             'REVIEW: investigate mechanism and model-specific sample loss',
                                                             'MONITOR: no automatic imputation/exclusion')))
  write_csv(candidate_audit, '03_rf_candidate_missingness_review.csv')
  # Counts by theory-guided block and student/school measurement level.
  block_groups <- split(seq_len(nrow(candidate_audit)),
                        interaction(candidate_audit$approved_working_primary_block,
                                    candidate_audit$measurement_level, drop=TRUE, lex.order=TRUE))
  block_rows <- lapply(block_groups, function(idx) {
    z <- candidate_audit[idx,,drop=FALSE]
    present <- z$present_in_stage2
    data.frame(approved_working_primary_block=z$approved_working_primary_block[1],
               measurement_level=z$measurement_level[1],
               n_candidates=nrow(z), n_present=sum(present), n_absent=sum(!present),
               n_system_na_at_least_5pct=sum(present & z$pct_system_na >= review_thresholds[1],na.rm=TRUE),
               n_system_na_at_least_20pct=sum(present & z$pct_system_na >= review_thresholds[2],na.rm=TRUE),
               n_with_valid_skip=sum(present & z$n_valid_skip > 0,na.rm=TRUE),
               n_with_random_skip=sum(present & z$n_random_skip > 0,na.rm=TRUE),
               n_strict_unavailability_at_least_20pct=sum(present & z$pct_strict_unavailable >= 20,na.rm=TRUE),
               stringsAsFactors=FALSE)
  })
  write_csv(do.call(rbind, block_rows), '03b_missingness_summary_by_rf_block_and_level.csv')
  present_names <- cand$cleaned_variable[cand$cleaned_variable %in% names(df)]
  add_check('historical_candidate_mapping', 'PASS', paste(length(present_names),
                                                          'present /', nrow(cand), 'historical candidates; missing entries retained in review table'))
  
  # School-level audit: one record per actual school and explicit within-school
  # inconsistency flags. A student's duplicate school value is NOT a new school.
  school_idx <- split(seq_len(n), school)
  school_names <- names(school_idx)
  school_candidates <- cand$cleaned_variable[tolower(trimws(cand$measurement_level)) == 'school level']
  school_candidates <- intersect(school_candidates, names(df))
  sc_rows <- list()
  sc_exceptions <- list()
  for (v in school_candidates) {
    mm <- categorise(df[[v]])
    na_school <- vapply(school_idx, function(idx) all(mm$na[idx]), logical(1))
    any_na_school <- vapply(school_idx, function(idx) any(mm$na[idx]), logical(1))
    un_school <- vapply(school_idx, function(idx) all(mm$unavailable[idx]), logical(1))
    any_un_school <- vapply(school_idx, function(idx) any(mm$unavailable[idx]), logical(1))
    distinct <- vapply(school_idx, function(idx) {
      a <- as.character(df[[v]][idx]); a[is.na(a)] <- '<SYSTEM_NA>'
      length(unique(a))
    }, integer(1))
    inconsistent <- names(distinct)[distinct > 1L]
    if (length(inconsistent)) sc_exceptions[[v]] <- data.frame(
      variable = v, school_id = inconsistent, n_distinct_within_school = distinct[inconsistent],
      stringsAsFactors = FALSE)
    sc_rows[[v]] <- data.frame(variable = v, n_schools = length(school_idx),
                               schools_all_system_na = sum(na_school),
                               schools_any_system_na = sum(any_na_school),
                               pct_schools_all_system_na = pct(sum(na_school), length(school_idx)),
                               schools_all_strict_unavailable = sum(un_school),
                               schools_any_strict_unavailable = sum(any_un_school),
                               pct_schools_all_strict_unavailable = pct(sum(un_school), length(school_idx)),
                               schools_inconsistent = length(inconsistent),
                               n_student_rows_system_na = sum(mm$na),
                               pct_student_rows_system_na = pct(sum(mm$na), n),
                               stringsAsFactors = FALSE)
  }
  school_audit <- if (length(sc_rows)) do.call(rbind, sc_rows) else
    data.frame(variable=character(), n_schools=integer())
  write_csv(school_audit, '04_school_candidate_missingness_279_schools.csv')
  inconsistencies <- if (length(sc_exceptions)) do.call(rbind, sc_exceptions) else
    data.frame(variable=character(),school_id=character(),n_distinct_within_school=integer())
  write_csv(inconsistencies, '05_school_within_school_inconsistencies.csv')
  add_check('school_level_internal_consistency',
            if (!nrow(inconsistencies)) 'PASS' else 'REVIEW',
            paste(nrow(inconsistencies), 'variable-school inconsistency cases'))
  
  # Strict availability matrix for candidate inventory only. Includes planned
  # skips as unavailable for UNSPECIFIED general-population model screening.
  avail <- matrix(FALSE, nrow=n, ncol=length(present_names),
                  dimnames=list(NULL, present_names))
  na_mat <- matrix(FALSE, nrow=n, ncol=length(present_names),
                   dimnames=list(NULL, present_names))
  skip_mat <- matrix(FALSE, nrow=n, ncol=length(present_names),
                     dimnames=list(NULL, present_names))
  for (j in seq_along(present_names)) {
    masks <- categorise(df[[present_names[j]]])
    avail[,j] <- !masks$unavailable
    na_mat[,j] <- masks$na
    skip_mat[,j] <- masks$valid | masks$random
  }
  # Honest descriptive screening: a 122-variable block is NOT one regression.
  partitions <- list()
  for (b in unique(cand$approved_working_primary_block)) {
    partitions[[paste0('block: ', b)]] <- cand$cleaned_variable[
      cand$approved_working_primary_block == b]
    for (level in c('Student level','School level')) {
      cols <- cand$cleaned_variable[cand$approved_working_primary_block == b &
                                      cand$measurement_level == level]
      if (length(cols)) partitions[[paste0('block+level: ', b, ' | ', level)]] <- cols
    }
  }
  screening <- list()
  retained_masks <- list()
  for (label in names(partitions)) {
    req <- partitions[[label]]
    present <- intersect(req, present_names)
    absent <- setdiff(req, present_names)
    mask <- if (length(present)) rowSums(avail[,present,drop=FALSE]) == length(present) else rep(TRUE,n)
    # Any absent candidate makes an all-candidates block definition incomplete;
    # report both observed-column coverage and absent count distinctly.
    screened_skip_vars <- present[colSums(skip_mat[,present,drop=FALSE]) > 0]
    retained_masks[[label]] <- mask
    screening[[label]] <- data.frame(screen = label,
                                     n_candidate_columns_requested = length(req), n_present = length(present),
                                     n_absent = length(absent), absent_variables = paste(absent, collapse=';'),
                                     n_candidates_with_explicit_skip = length(screened_skip_vars),
                                     n_rows_complete_present_only = sum(mask),
                                     pct_rows_complete_present_only = pct(sum(mask),n),
                                     weighted_pct_complete_present_only = pct(sum(w[mask]),sum(w)),
                                     n_schools_with_complete_record = length(unique(school[mask])),
                                     n_schools_with_no_complete_record = length(unique(school)) - length(unique(school[mask])),
                                     interpretation = if (length(absent)) 'PARTIAL HISTORICAL BLOCK: one or more candidates absent' else
                                       if (length(screened_skip_vars)) 'SCREENING ONLY: includes conditional/routed/skip items' else
                                         'SCREENING ONLY: not a planned regression specification',
                                     stringsAsFactors=FALSE)
  }
  screening_df <- do.call(rbind, screening)
  write_csv(screening_df, '06_joint_availability_by_rf_block_SCREENING_ONLY.csv')
  
  # Burden of NA versus skip-based unavailability, across the RF universe.
  student_burden <- data.frame(student_id=student, school_id=school,
                               n_candidate_system_na = rowSums(na_mat),
                               n_candidate_explicit_skip = rowSums(skip_mat),
                               n_candidate_strict_unavailable = rowSums(!avail),
                               pct_candidate_system_na = 100*rowMeans(na_mat),
                               pct_candidate_explicit_skip = 100*rowMeans(skip_mat),
                               pct_candidate_strict_unavailable = 100*rowMeans(!avail),
                               stringsAsFactors=FALSE)
  # Row-level file contains only anonymous PISA IDs; no questionnaire answers.
  write_csv(student_burden, '07_student_level_missingness_burden.csv')
  school_burden <- do.call(rbind, lapply(school_idx, function(idx) {
    data.frame(school_id=school[idx[1]], n_students=length(idx),
               pct_students_any_candidate_system_na = pct(sum(student_burden$n_candidate_system_na[idx]>0),length(idx)),
               mean_pct_candidate_system_na = mean(student_burden$pct_candidate_system_na[idx]),
               mean_pct_candidate_strict_unavailable = mean(student_burden$pct_candidate_strict_unavailable[idx]),
               stringsAsFactors=FALSE)
  }))
  write_csv(school_burden, '08_school_level_missingness_burden.csv')
  
  # Top co-missingness associations, calculated from TRUE SYSTEM NA only.
  # Pairwise Jaccard overlap is descriptive, not evidence of MCAR/MAR/MNAR.
  cm <- crossprod(na_mat * 1)
  nn <- colSums(na_mat)
  pair_idx <- which(upper.tri(cm), arr.ind=TRUE)
  pair_n <- cm[pair_idx]
  union_n <- nn[pair_idx[,1]] + nn[pair_idx[,2]] - pair_n
  jaccard <- ifelse(union_n > 0, pair_n / union_n, NA_real_)
  pair_tbl <- data.frame(variable_1 = colnames(na_mat)[pair_idx[,1]],
                         variable_2 = colnames(na_mat)[pair_idx[,2]],
                         n_na_1 = nn[pair_idx[,1]], n_na_2=nn[pair_idx[,2]],
                         n_both_system_na=pair_n,
                         jaccard_system_na=jaccard, stringsAsFactors=FALSE)
  pair_tbl <- pair_tbl[is.finite(pair_tbl$jaccard_system_na) &
                         pair_tbl$n_both_system_na >= 10,,drop=FALSE]
  if (nrow(pair_tbl)) pair_tbl <- pair_tbl[order(-pair_tbl$jaccard_system_na,
                                                 -pair_tbl$n_both_system_na),,drop=FALSE]
  write_csv(utils::head(pair_tbl, max_pair_rows),
            '09_top_candidate_system_na_co_missingness_pairs.csv')
  
  # Missingness by observable contextual characteristics. Unweighted category
  # boundaries and simple student-weighted descriptive percentages only.
  stratum <- list()
  if ('st_student_gender' %in% names(df)) {
    g <- as.character(df$st_student_gender)
    g[is.na(g)] <- '<SYSTEM_NA>'
    stratum[['gender']] <- g
  }
  if ('stdv_escs_index' %in% names(df) && is.numeric(df$stdv_escs_index)) {
    z <- df$stdv_escs_index
    ok <- is.finite(z)
    quant <- if (any(ok)) unique(stats::quantile(z[ok], probs=seq(0,1,.25),na.rm=TRUE)) else numeric()
    ses <- rep('<SYSTEM_NA>', n)
    if (length(quant) >= 2) {
      ses[ok] <- as.character(cut(z[ok], breaks=quant, include.lowest=TRUE,
                                  labels=FALSE))
      ses[ok] <- paste0('ESCS_unweighted_quartile_', ses[ok])
    } else ses[ok] <- 'ESCS_observed_no_quantile_spread'
    stratum[['ESCS']] <- ses
  }
  if ('st_student_grade_level' %in% names(df)) {
    g <- as.character(df$st_student_grade_level)
    g[is.na(g)] <- '<SYSTEM_NA>'
    if (length(unique(g)) <= 18L) stratum[['grade']] <- g
  }
  flagged <- candidate_audit$cleaned_variable[
    candidate_audit$present_in_stage2 &
      (candidate_audit$pct_system_na >= review_thresholds[1] |
         candidate_audit$pct_strict_unavailable >= review_thresholds[2])]
  stratified_rows <- list()
  for (v in flagged) {
    m <- categorise(df[[v]])
    for (s in names(stratum)) {
      vals <- stratum[[s]]
      for (category in unique(vals)) {
        idx <- which(vals == category)
        stratified_rows[[length(stratified_rows)+1L]] <- data.frame(
          variable=v, stratum=s, category=category,
          n_students=length(idx),
          n_system_na=sum(m$na[idx]),
          pct_system_na=pct(sum(m$na[idx]),length(idx)),
          weighted_pct_system_na=pct(sum(w[idx][m$na[idx]]),sum(w[idx])),
          n_strict_unavailable=sum(m$unavailable[idx]),
          pct_strict_unavailable=pct(sum(m$unavailable[idx]),length(idx)),
          weighted_pct_strict_unavailable=pct(sum(w[idx][m$unavailable[idx]]),sum(w[idx])),
          stringsAsFactors=FALSE)
      }
    }
  }
  stratified_df <- if (length(stratified_rows)) do.call(rbind, stratified_rows) else
    data.frame(variable=character(),stratum=character(),category=character())
  write_csv(stratified_df, '10_flagged_candidates_missingness_by_context.csv')
  
  # Compare observed covariates for retained vs excluded groups, using
  # student weights only. No t-tests, no PV01 pseudo-outcome, no inference.
  profiling_vars <- intersect(c('stdv_escs_index','stdv_student_age',
                                'icdv_ict_self_efficacy','st_student_gender'), names(df))
  compare_mask <- function(label, mask) {
    out <- list()
    for (v in profiling_vars) {
      x <- df[[v]]
      m <- categorise(x)
      for (grp in c('available','unavailable')) {
        idx <- if (grp == 'available') which(mask) else which(!mask)
        good <- idx[!m$unavailable[idx]]
        if (is.numeric(x)) {
          mean_w <- if (length(good) && sum(w[good]) > 0)
            stats::weighted.mean(x[good],w[good]) else NA_real_
          out[[length(out)+1L]] <- data.frame(screen=label, group=grp,
                                              covariate=v, measure='weighted_mean_observed', category='',
                                              n_group=length(idx), n_valid=length(good), value=mean_w,
                                              stringsAsFactors=FALSE)
        } else {
          categories <- sort(unique(as.character(x[good])))
          # All observed categories, capped for usability.
          if (length(categories) > 12L) categories <- utils::head(categories,12)
          for (category in categories) {
            val <- pct(sum(w[good][as.character(x[good]) == category]),sum(w[good]))
            out[[length(out)+1L]] <- data.frame(screen=label, group=grp,
                                                covariate=v, measure='weighted_pct_category_among_observed',
                                                category=category,n_group=length(idx),n_valid=length(good),
                                                value=val, stringsAsFactors=FALSE)
          }
        }
      }
    }
    if (length(out)) do.call(rbind,out) else NULL
  }
  profile_rows <- lapply(names(retained_masks), function(z)
    compare_mask(z, retained_masks[[z]]))
  profile_rows <- Filter(Negate(is.null), profile_rows)
  profiling_df <- if (length(profile_rows)) do.call(rbind,profile_rows) else
    data.frame(screen=character(),group=character(),covariate=character())
  write_csv(profiling_df,'11_weighted_covariate_profiles_screened_samples.csv')
  
  # Separate raw code flag report. Context from official variable mapping is
  # retained, but no automatic conversion is ever applied.
  raw_review <- all_audit[all_audit$n_raw_95_97_98_99_to_verify > 0,
                          c('variable','original_code','variable_class','n_raw_95_97_98_99_to_verify',
                            'mapping_missing_value_handling','mapping_skip_logic'),drop=FALSE]
  raw_review$decision <- 'VERIFY LABEL/CODEBOOK; DO NOT AUTOMATICALLY MARK MISSING'
  write_csv(raw_review,'12_unverified_raw_special_codes.csv')
  
  # Detailed targeted ST260/ST261 table: the official route cannot be
  # reconstructed by guessing factor codes; retain previously approved hold.
  st_codes <- paste0('ST261Q',sprintf('%02d',1:11),'JA')
  st_idx <- match(st_codes,cand$original_pisa_code)
  st_present <- cand$cleaned_variable[st_idx[!is.na(st_idx)]]
  st_present <- intersect(st_present,names(df))
  # Include ST261Q03 if present via canonical mapping, even if not RF-selected.
  mapping_names <- map$renamed_variable[match(st_codes,map$original_variable_name)]
  st_present <- unique(c(st_present, intersect(mapping_names,names(df))))
  st_rows <- lapply(st_present, function(v) {
    mm <- categorise(df[[v]])
    data.frame(variable=v,system_na=sum(mm$na),valid_skip=sum(mm$valid),
               random_skip=sum(mm$random),strict_available=sum(!mm$unavailable),
               note='ST261 conditional routing: no No-recoding, primary-model hold unchanged',
               stringsAsFactors=FALSE)
  })
  st_routing <- if (length(st_rows)) do.call(rbind,st_rows) else
    data.frame(variable=character(),system_na=integer(),valid_skip=integer(),
               random_skip=integer(),strict_available=integer(),note=character())
  write_csv(st_routing,'13_st261_labelled_skip_counts_NO_ROUTE_INFERENCE.csv')
  
  # Backward-compatible optional specifications: descriptive screening ONLY.
  # Dedicated joint-model availability belongs to the later model-availability
  # script; leaving this optional facility here avoids breaking earlier audits.
  template <- data.frame(model_id=character(),predictor=character(),
                         outcome=character())
  write_csv(template,'00_optional_model_specifications_TEMPLATE.csv')
  specifications <- list()
  if (!is.null(model_specs_csv)) {
    spec <- utils::read.csv(model_specs_csv,stringsAsFactors=FALSE,check.names=FALSE)
    if (!all(c('model_id','predictor','outcome') %in% names(spec)))
      fail('Model specification needs model_id, predictor, outcome columns')
    spec <- spec[!is.na(spec$model_id) & nzchar(trimws(spec$model_id)) &
                   !is.na(spec$predictor) & nzchar(trimws(spec$predictor)),,drop=FALSE]
    if (!nrow(spec)) fail('Supplied model specifications contain no predictor rows')
    spec$outcome <- toupper(trimws(spec$outcome))
    if (any(!spec$outcome %in% c('MATH','READ','SCIE')))
      fail('Supported outcomes: MATH, READ, SCIE')
    if (any(!spec$predictor %in% names(df)))
      fail(paste('Model specification contains absent variables:',
                 paste(unique(spec$predictor[!spec$predictor %in% names(df)]),collapse=', ')))
    if (anyDuplicated(spec[,c('model_id','predictor')]))
      fail('Duplicate model_id + predictor rows')
    modids <- unique(spec$model_id)
    for (id in modids) {
      block <- spec[spec$model_id==id,,drop=FALSE]
      if (length(unique(block$outcome))!=1L)
        fail(paste('Multiple outcomes assigned to model_id:', id))
      req <- unique(block$predictor)
      mask <- rowSums(avail[,intersect(req,present_names),drop=FALSE]) ==
        length(intersect(req,present_names))
      # Extra covariates that are not among historical RF candidates still count.
      outside <- setdiff(req,present_names)
      for (v in outside) mask <- mask & !categorise(df[[v]])$unavailable
      pv_cols <- paste0('PV',seq_len(10),block$outcome[1])
      pv_valid <- Reduce('&', lapply(df[pv_cols], function(z) is.finite(z)))
      mask <- mask & pv_valid & is.finite(w) & w>0
      specifications[[id]] <- data.frame(model_id=id,outcome=block$outcome[1],
                                         n_predictors=length(req), predictor_list=paste(req,collapse=';'),
                                         n_complete=sum(mask), pct_complete=pct(sum(mask),n),
                                         weighted_pct_complete=pct(sum(w[mask]),sum(w)),
                                         n_schools_with_complete_records=length(unique(school[mask])),
                                         n_schools_lost=length(unique(school))-length(unique(school[mask])),
                                         any_labelled_skips=any(vapply(req,function(v)
                                           any(categorise(df[[v]])$valid | categorise(df[[v]])$random),logical(1))),
                                         note='Descriptive feasibility ONLY; not fitted survey-weighted regression',
                                         stringsAsFactors=FALSE)
    }
  }
  spec_df <- if (length(specifications)) do.call(rbind,specifications) else
    data.frame(model_id=character(),outcome=character(),n_predictors=integer(),
               predictor_list=character(),n_complete=integer(),pct_complete=numeric(),
               weighted_pct_complete=numeric(),n_schools_with_complete_records=integer(),
               n_schools_lost=integer(),any_labelled_skips=logical(),note=character())
  write_csv(spec_df,'14_researcher_model_joint_availability_IF_SUPPLIED.csv')
  
  # Researcher-facing shortlist: no automatic imputation decision.
  review <- candidate_audit[candidate_audit$present_in_stage2 &
                              (candidate_audit$pct_system_na >= review_thresholds[1] |
                                 candidate_audit$pct_strict_unavailable >= review_thresholds[2] |
                                 candidate_audit$n_raw_95_97_98_99_to_verify > 0),
                            c('cleaned_variable','original_pisa_code','measurement_level',
                              'approved_working_primary_block','pct_system_na','pct_valid_skip',
                              'pct_random_skip','pct_strict_unavailable','review_reason',
                              'recommended_review'),drop=FALSE]
  review$researcher_decision <- ''
  review$researcher_rationale <- ''
  review$decision_date <- ''
  review <- review[order(-review$pct_system_na,-review$pct_strict_unavailable),,drop=FALSE]
  write_csv(review,'15_researcher_missingness_decision_queue.csv')
  
  # A minimal manuscript-ready narrative and methodological caveats.
  n_5_all <- sum(all_audit$pct_system_na >= review_thresholds[1])
  n_5_candidate <- sum(candidate_audit$present_in_stage2 &
                         candidate_audit$pct_system_na >= review_thresholds[1],na.rm=TRUE)
  n_20_candidate <- sum(candidate_audit$present_in_stage2 &
                          candidate_audit$pct_system_na >= review_thresholds[2],na.rm=TRUE)
  note_lines <- c(
    '# Stage 2 missingness audit — interpretation notes', '',
    paste0('Audit run: `',basename(run_dir),'`'),
    paste0('Input: `',data_rds,'`'),
    paste0('Student records: ',nfmt(n),'; distinct schools: ',nfmt(length(school_idx))),
    paste0('Variables: ',ncol(df),'; historical RF candidates: ',nrow(cand),
           '; available candidate columns: ',length(present_names)),
    paste0('Variables at or above ',review_thresholds[1],'% SYSTEM NA: ',n_5_all,
           '; RF candidates: ',n_5_candidate,'; RF candidates at or above ',
           review_thresholds[2],'% SYSTEM NA: ',n_20_candidate), '',
    '## Definitions',
    '- System NA = `is.na()`; separately counted from labelled skips.',
    '- Explicit `valid_skip`/`random_skip` are not considered system NA.',
    '- Strict unavailable = system NA + labelled skips + other labelled nonresponse + nonfinite numeric values.',
    '- Raw 95/97/98/99 codes remain PROVISIONALLY available until reviewed against the codebook; estimates of analytical availability may be optimistic for such items.',
    '- Raw 95/97/98/99 values are flagged for codebook verification, never globally transformed.',
    '- Candidate category levels 9/95/97/98/99/999 are separately flagged for item-specific verification.',
    '- Student-weighted sample coverage is DESCRIPTIVE; no replicate-weight SE or PV-pooled inference is computed.',
    '- School-level missingness is reported over 279 schools (unweighted); student rows are not schools.',
    '- Seven RF blocks are candidate inventories, not prespecified regression equations.',
    '- The existing researcher missingness decision register is READ ONLY and is never overwritten.',
    '- Substantive questionnaire response validity and regression contrasts require later predictor review.',
    '- A complete-case count is not an unbiasedness test; examine selective exclusion and subject-matter rationale.',
    '- No data imputation, automatic deletion, new predictor selection or outcome modelling occurs here.', '',
    '## Interpretation',
    'Historical 5% and 20% cutoffs are review prompts, not universal OECD imputation requirements.',
    'Questionnaire routing and earlier targeted imputation provenance must be verified separately.',
    'Missingness patterns alone do not establish MCAR/MAR/MNAR.',
    'Use optional model-specific joint-availability audit once researcher model specifications exist.',
    'Use all ten PVs and 80 replicate weights for actual design-based regression later.', '',
    '## Supporting references',
    '- OECD PISA 2022 Technical Report, PISA research documentation (weights and plausible values).',
    '- STROBE explanation and elaboration (missingness reporting).',
    '- TARMOS framework (observational-study missingness planning and reporting).',
    '- PhD RMarkdown May 2026, §5.3.3 and targeted imputation sections.'
  )
  writeLines(note_lines, file.path(run_dir,'17_missingness_methodology_notes.md'), useBytes=TRUE)
  
  # -------------------------------------------------------------------------
  # Read-only predictor coding, factor-level and category-frequency report.
  # A factor's order is NOT a defensible regression contrast by itself.
  # Capture levels exactly; preserve valid/random skips and Not applicable.
  # -------------------------------------------------------------------------
  coding_rows <- lapply(cand$cleaned_variable, function(v) {
    if (!v %in% names(df)) return(data.frame(
      variable=v, present=FALSE, r_class=NA_character_, is_factor=NA,
      is_ordered=NA, n_levels_declared=NA_integer_,
      declared_levels=NA_character_, n_substantive_observed=NA_integer_,
      n_distinct_substantive=NA_integer_,
      needs_categorical_contrast_review=NA,
      stringsAsFactors=FALSE))
    x <- df[[v]]
    cc <- categorise(x)
    ok <- !cc$unavailable
    data.frame(variable=v, present=TRUE,
               r_class=paste(class(x),collapse=' / '),
               is_factor=is.factor(x), is_ordered=is.ordered(x),
               n_levels_declared=if (is.factor(x)) length(levels(x)) else NA_integer_,
               declared_levels=if (is.factor(x)) paste(levels(x),collapse=' || ') else NA_character_,
               n_substantive_observed=sum(ok),
               n_distinct_substantive=length(unique(as.character(x[ok]))),
               needs_categorical_contrast_review=is.factor(x) || is.character(x),
               stringsAsFactors=FALSE)
  })
  coding <- do.call(rbind, coding_rows)
  write_csv(coding, '21_candidate_classes_and_declared_levels.csv')
  factor_candidates <- intersect(cand$cleaned_variable[
    vapply(cand$cleaned_variable,function(v)
      v %in% names(df) && (is.factor(df[[v]]) || is.character(df[[v]])),
      logical(1))],names(df))
  freq_rows <- lapply(factor_candidates, function(v) {
    x <- df[[v]]
    char <- as.character(x)
    char[is.na(char)] <- '<SYSTEM_NA>'
    tab <- table(char, useNA='no')
    label <- names(tab)
    data.frame(variable=v, response_level=label,
               n_students=as.integer(tab), percent_student_rows=100*as.integer(tab)/n,
               label_type=ifelse(label == '<SYSTEM_NA>', 'system_na',
                                 ifelse(tolower(label) %in% c('valid_skip','random_skip'),
                                        'questionnaire_skip',
                                        ifelse(tolower(label) %in%
                                                 c('missing','no_response','invalid','missing_response'),
                                               'explicit_nonresponse',
                                               ifelse(label %in% c('9','95','97','98','99','999'),
                                                      'POTENTIAL_MISSING_CODE_VERIFY_BY_ITEM','observed_response')))),
               stringsAsFactors=FALSE)
  })
  coding_freq <- if (length(freq_rows)) do.call(rbind, freq_rows) else
    data.frame(variable=character(),response_level=character(),
               n_students=integer(), percent_student_rows=numeric(),
               label_type=character(),stringsAsFactors=FALSE)
  write_csv(coding_freq,'22_candidate_categorical_level_frequencies.csv')
  n_zero_substantive <- sum(coding$present &
                              coding$n_distinct_substantive < 2,na.rm=TRUE)
  add_check('candidate_coding_level_inventory_created','PASS',
            paste(nrow(coding),'candidate rows;',length(factor_candidates),
                  'factor/character candidates;',n_zero_substantive,
                  'candidates with fewer than two substantive levels'))
  # Near-zero variation and multivariable collinearity belong to later
  # predictor-suitability screening, rather than this missingness audit.
  
  # -------------------------------------------------------------------------
  # Read-only reconciliation of the researcher's existing decision register.
  # Never publish blank generated decisions as if they superseded the register.
  # -------------------------------------------------------------------------
  if (register_present) {
    reg <- utils::read.csv(decision_register_csv,
                           stringsAsFactors=FALSE, check.names=FALSE, na.strings=c(''))
    required_decision_cols <- c('cleaned_variable','researcher_decision',
                                'researcher_rationale','decision_date','primary_model_disposition',
                                'researcher_approval','required_follow_up')
    add_check('decision_register_has_required_columns',
              if (all(required_decision_cols %in% names(reg))) 'PASS' else 'FAIL',
              paste('Register rows:',nrow(reg)))
    add_check('decision_register_unique_candidate_names',
              if (!anyNA(reg$cleaned_variable) &&
                  !anyDuplicated(reg$cleaned_variable)) 'PASS' else 'FAIL',
              'Decision register must have unique, non-missing cleaned names')
    extra_reg <- setdiff(reg$cleaned_variable,cand$cleaned_variable)
    add_check('decision_register_names_in_candidate_inventory',
              if (!length(extra_reg)) 'PASS' else 'REVIEW',
              paste('Unexpected names:',paste(extra_reg,collapse='; ')))
    # Date, approval and decision text are researcher-controlled.
    # Output only: do not normalise dates or overwrite text.
    register_snapshot <- merge(reg,
                               candidate_audit[,c('cleaned_variable','present_in_stage2',
                                                  'pct_system_na','pct_strict_unavailable')],
                               by='cleaned_variable',all.x=TRUE,sort=FALSE,suffixes=c('_registered','_current'))
    register_snapshot <- register_snapshot[match(reg$cleaned_variable,
                                                 register_snapshot$cleaned_variable),,drop=FALSE]
    write_csv(register_snapshot,'23_decision_register_readonly_reconciliation.csv')
    nonempty <- function(x) !is.na(x) & nzchar(trimws(as.character(x)))
    researcher_done <- nonempty(reg$researcher_decision) &
      nonempty(reg$researcher_rationale)
    review_summary <- data.frame(
      register_status='READ_ONLY_SOURCE_PRESERVED',
      n_register_rows=nrow(reg),
      n_with_researcher_decision=sum(researcher_done),
      n_without_researcher_decision=sum(!researcher_done),
      n_unexpected_candidate_names=length(extra_reg),
      stringsAsFactors=FALSE)
    write_csv(review_summary,'24_decision_register_completion_summary.csv')
    add_check('researcher_decisions_not_rewritten','PASS',
              paste(sum(researcher_done),'documented decisions; remaining review items not automatically resolved'))
  } else {
    write_csv(data.frame(register_status='NOT_AVAILABLE_FOR_RECONCILIATION',
                         n_register_rows=NA_integer_,n_with_researcher_decision=NA_integer_,
                         n_without_researcher_decision=NA_integer_,
                         n_unexpected_candidate_names=NA_integer_),
              '24_decision_register_completion_summary.csv')
    add_check('researcher_decision_register_available','REVIEW',
              'No researcher-controlled register found; do not infer approval from blank output')
  }
  
  after_md5 <- unname(tools::md5sum(input_paths))
  add_check('read_only_source_integrity',
            if (identical(before_md5,after_md5)) 'PASS' else 'FAIL',
            'All input files unchanged by audit')
  add_check('no_imputation_performed','PASS',
            'Audit performs no missing-value replacement, no row/column deletion, no dataset save')
  add_check('unavailable_historical_candidates',
            if (length(present_names) == nrow(cand)) 'PASS' else 'REVIEW',
            paste(setdiff(cand$cleaned_variable,present_names),collapse='; '))
  write_csv(do.call(rbind,checks),'16_audit_checks.csv')
  manifest <- data.frame(key=c('dataset_rds','dataset_md5','candidate_inventory',
                               'candidate_md5','mapping_csv','mapping_md5','model_specifications_csv',
                               'run_dir','student_n','school_n','dataset_variables','candidate_n',
                               'candidates_present','review_threshold_pct','priority_threshold_pct',
                               'script01_verified_audit_run','script01_linkage_status',
                               'decision_register_csv','decision_register_md5'),
                         value=c(data_rds,before_md5[1],candidate_csv,before_md5[2],
                                 mapping_csv,before_md5[3],
                                 if (is.null(model_specs_csv)) 'NOT_SUPPLIED' else model_specs_csv,
                                 run_dir,n,length(school_idx),ncol(df),nrow(cand),length(present_names),
                                 review_thresholds[1],review_thresholds[2],
                                 if (is.null(script01_match)) 'NOT_VERIFIED' else
                                   script01_match$script01_audit_dir,
                                 linkage$linkage_status,
                                 if (register_present) decision_register_csv else 'NOT_SUPPLIED',
                                 if (register_present) as.character(before_md5[length(before_md5)])
                                 else 'NOT_SUPPLIED'),stringsAsFactors=FALSE)
  write_csv(manifest,'00_input_provenance_manifest.csv')
  # A single status for downstream workflow, not approval of any final model.
  critical_ok <- all(vapply(checks,function(z) z$status != 'FAIL',logical(1)))
  stage2_status <- if (critical_ok && !is.null(script01_match))
    'PROCEED_TO_SCRIPT03_RF_HANDOFF_WITH_DOCUMENTED_CANDIDATE_REVIEWS' else
      'REVIEW_PRIOR_TO_SCRIPT03'
  write_csv(data.frame(stage='Stage 2 Script 02', status=stage2_status,
                       accepted_dataset=data_rds, candidates_present=length(present_names),
                       total_candidates=nrow(cand),
                       interpretive_limit='Readiness screening only; NOT regression-model approval',
                       stringsAsFactors=FALSE),'25_pre_modelling_readiness_decision.csv')
  cat('\nSTAGE 2 SCRIPT 02 READINESS + MISSINGNESS AUDIT COMPLETE (READ ONLY)\n',
      'Input: ',data_rds,'\n',
      'Historical RF candidates present: ',length(present_names),'/',nrow(cand),'\n',
      'Candidates >=',review_thresholds[1],'% system NA: ',n_5_candidate,'\n',
      'Candidates >=',review_thresholds[2],'% system NA: ',n_20_candidate,'\n',
      'Script 01 checksum linkage: ',linkage$linkage_status,'\n',
      'Readiness status: ',stage2_status,'\n',
      'Model-specific specifications: ',if (is.null(model_specs_csv)) 'not supplied' else 'audited','\n',
      'Audit directory: ',run_dir,'\n',sep='')
  invisible(list(run_dir=run_dir,all_missingness=all_audit,
                 candidates=candidate_audit,school=school_audit,screening=screening_df,
                 model_availability=spec_df,checks=do.call(rbind,checks)))
}

# Execute from the project root; alter paths above only if project layout differs.
run_inferential_missingness_audit()
