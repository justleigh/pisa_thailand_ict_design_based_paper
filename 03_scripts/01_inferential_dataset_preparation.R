# =============================================================================
# 01_inferential_dataset_preparation.R
# PISA 2022 Thailand | Paper 2 / Stage 2 | REFINED v2.1, AUDIT-FIRST
# =============================================================================
# Inputs: Cleaned_16 .rds (retains targeted Stage 1 corrections; predates blanket
#         Cleaned_17 numeric-median/categorical-mode imputation).
#         Canonical PISA original-to-cleaned variable mapping CSV.
# Default mode VERIFY_EXISTING: independently reproduce Stage 2 v2 IN MEMORY,
# compare every R object component with the accepted v2 RDS, and write audit
# reports ONLY. This mode never overwrites or recreates the modelling dataset.
# Optional CREATE_VERSIONED mode requires an explicit NEW version (e.g. v3).
# No Cleaned_17/18/19/22/24 dataset is used as a data input. No NA imputation.
# The pre-transformation Cleaned_1 CSV is an additional VERIFICATION SOURCE ONLY:
# it restores source code 6 (Not applicable) for the six ST322 RF candidate
# questions, matched exactly on original student IDs. No other source values
# are copied from that CSV. This corrects a verified Cleaned_16 coding error.
# NOTE: This script intentionally FAILS if question responses cannot be mapped
# explicitly to the questionnaire scale, rather than inferring their order.
# The audited Script24 score implementation is not bundled here. This script
# independently reconstructs the five measures and, by default, REQUIRES exact
# five-composite score/NA parity against the audited reference file.
# ST307 composite is NEVER reconstructed or approved for modelling here.
# ST260/ST261 routing retained as in Cleaned_16; no blanket skip substitutions.
# This script cannot reconstruct WHY the earlier Cleaned_1-to-Cleaned_16 sample
# exclusions or inherited targeted imputations occurred; provenance limitations
# are documented explicitly rather than inferred from current data.
# =============================================================================

run_stage2_preparation <- function(
    source_path = 'data/private/processed/2022/pisa2022_cleaned_16_final_cleaned_data.rds',
    mapping_path = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    original_st322_csv = 'data/private/processed/2022/pisa2022_cleaned_1_initial_data_removal.csv',
    output_root = 'output/private/inferential_modeling/2022/stage2_dataset_preparation',
    processed_root = 'data/private/processed/2022',
    audited_composite_scores_rds = paste0(
      'output/private/inferential_modeling/2022/',
      'composite_recalculation_cleaned22/20261107_160204_pid85127/',
      '08_recalculated_scores_AUDIT_ONLY.rds'),
    output_mode = c('verify_existing', 'create_versioned'),
    accepted_v2_rds = file.path(processed_root, 'pisa2022_stage2_inferential_base_v2.rds'),
    new_version = NULL,
    expected_n_students = 8096L,
    expected_n_schools = 279L,
    expected_n_columns = 1099L,
    allowed_unmapped_prefixed_names = 'st_covid_inconsistency_flag'
) {
  output_mode <- match.arg(output_mode)
  stop_if <- function(condition, message) if (isTRUE(condition)) stop(message, call. = FALSE)
  if (output_mode == 'verify_existing') {
    stop_if(!is.null(new_version),
            'Do not specify new_version in verify_existing mode')
    stop_if(!file.exists(accepted_v2_rds),
            paste('Accepted Stage 2 v2 RDS unavailable for verification:', accepted_v2_rds))
  } else {
    stop_if(length(new_version) != 1L || is.na(new_version) ||
              !grepl('^v[0-9]+$', new_version),
            'create_versioned requires a new_version such as v3')
    stop_if(as.integer(sub('^v', '', new_version)) < 3L,
            'Versioned creation must target v3 or later; existing v1/v2 are frozen')
  }
  stop_if(is.null(audited_composite_scores_rds),
          'Exact parity reference is required for this refined Script 01')
  stop_if(!file.exists(audited_composite_scores_rds),
          paste('Required independent composite parity reference absent:',
                audited_composite_scores_rds))
  norm <- function(x) trimws(gsub('[[:space:]]+', ' ', as.character(x)))
  csv <- function(x, f) utils::write.csv(x, f, row.names = FALSE, na = '')
  stop_if(!file.exists(source_path), paste('Missing Cleaned_16:', source_path))
  stop_if(!file.exists(mapping_path), paste('Missing authoritative mapping:', mapping_path))
  stop_if(!file.exists(original_st322_csv),
          paste('Missing pre-transformation ST322 verification source:', original_st322_csv))
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  dir.create(processed_root, recursive = TRUE, showWarnings = FALSE)
  stamp <- format(Sys.time(), '%Y%m%d_%H%M%S')
  run_dir <- file.path(output_root, paste0('run_', stamp, '_pid', Sys.getpid()))
  stop_if(dir.exists(run_dir), 'Audit run directory collision')
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  event <- list()
  record <- function(name, status, details) {
    event[[length(event) + 1L]] <<- data.frame(check = name, status = status,
                                               details = as.character(details),
                                               stringsAsFactors = FALSE)
    if (identical(status, 'FAIL')) {
      csv(do.call(rbind, event), file.path(run_dir,
                                           '05_preparation_and_verification_checks.csv'))
      stop(paste('CHECK FAILED:', name, details), call. = FALSE)
    }
  }
  source_md5_before <- unname(tools::md5sum(source_path))
  mapping_md5_before <- unname(tools::md5sum(mapping_path))
  st322_source_md5_before <- unname(tools::md5sum(original_st322_csv))
  parity_ref_md5_before <- unname(tools::md5sum(audited_composite_scores_rds))
  accepted_md5_before <- if (output_mode == 'verify_existing')
    unname(tools::md5sum(accepted_v2_rds)) else NA_character_
  df <- readRDS(source_path)
  original_source_df <- df
  stop_if(!is.data.frame(df) || anyDuplicated(names(df)) > 0L,
          'Cleaned_16 must be a data frame with unique column names')
  map <- utils::read.csv(mapping_path, stringsAsFactors = FALSE,
                         check.names = FALSE, na.strings = c('', 'NA'))
  record('source_loaded', 'PASS', paste(nrow(df), 'rows;', ncol(df), 'columns'))
  stop_if(!all(c('original_variable_name', 'renamed_variable') %in% names(map)),
          'Mapping is missing original_variable_name / renamed_variable')
  original_column_order <- names(df)
  original_ncol <- ncol(df)
  # Do NOT attempt prefix ranges when endpoints are missing or reordered.
  ranges <- list(
    st = c('student_grade_level', 'effort_accurate_pisa'),
    ic = c('school_use_desktop_laptop', 'can_represent_solution_steps'),
    stdv = c('test_effort_actual', 'escs_index'),
    icdv = c('ict_at_school', 'ict_self_efficacy'),
    sc = c('community_type', 'preparedness_remote_instruction'),
    scdv = c('school_type_derived', 'digital_learning_preparedness'))
  flag_exclusions <- c('perception_straight_line_flag',
                       'feeling_straight_line_flag',
                       'persistence_straight_line_flag',
                       'math_class_periods_flag', 'total_class_periods_flag')
  renamed <- original_column_order
  name_log <- list()
  touched <- character()
  for (prefix in names(ranges)) {
    endpoints <- ranges[[prefix]]
    pos <- match(endpoints, original_column_order)
    stop_if(anyNA(pos), paste('Missing rename endpoints:', prefix,
                              paste(endpoints[is.na(pos)], collapse=', ')))
    stop_if(pos[1] > pos[2], paste('Reversed rename endpoints:', prefix))
    group <- original_column_order[seq.int(pos[1], pos[2])]
    if (prefix == 'st') group <- setdiff(group, flag_exclusions)
    stop_if(length(intersect(group, touched)) > 0,
            paste('Overlapping prefix ranges:', prefix))
    touched <- c(touched, group)
    i <- match(group, original_column_order)
    # Enforce mapping agreement rather than quietly assigning wrong prefixes.
    m <- match(group, map$renamed_variable)
    # The mapping includes already-prefixed names. Compare only when found.
    expected <- paste0(prefix, '_', group)
    stop_if(anyDuplicated(map$renamed_variable[!is.na(map$renamed_variable)]) > 0,
            'Canonical mapping has duplicate renamed_variable entries')
    unmatched <- expected[!expected %in% map$renamed_variable]
    # Some historical variables may legitimately be absent in metadata; log
    # these rather than deriving any questionnaire semantics from them.
    renamed[i] <- expected
    name_log[[prefix]] <- data.frame(old_name = group, new_name = expected,
                                     prefix = prefix,
                                     metadata_match = expected %in% map$renamed_variable,
                                     stringsAsFactors = FALSE)
  }
  stop_if(anyDuplicated(renamed) > 0, 'Renaming produced duplicate column names')
  names(df) <- renamed
  name_audit <- do.call(rbind, name_log)
  csv(name_audit, file.path(run_dir, '01_prefix_renaming_crosswalk.csv'))
  unmatched_prefixed <- sort(unique(name_audit$new_name[!name_audit$metadata_match]))
  allowed_unmatched <- sort(unique(allowed_unmapped_prefixed_names))
  record('metadata_renaming_exception_set',
         if (all(unmatched_prefixed %in% allowed_unmatched)) 'PASS' else 'FAIL',
         paste('Unmatched prefixed columns:',
               paste(unmatched_prefixed, collapse = '; '),
               '| permitted documented exceptions:',
               paste(allowed_unmatched, collapse = '; ')))
  record('renaming_integrity', 'PASS', paste(length(touched), 'columns prefixed;',
                                             sum(!name_audit$metadata_match),
                                             'not matched in canonical mapping'))
  record('dimensions_after_rename', if (ncol(df) == original_ncol && nrow(df) == expected_n_students) 'PASS' else 'FAIL',
         paste(nrow(df), 'x', ncol(df)))
  
  
  # -------------------------------------------------------------------------
  # Correct verified ST322 coding error from Stage 1 preprocessing.
  # Original questionnaire: 1-5=frequency; 6=Not applicable; 97=random skip;
  # 99=missing response. Earlier factor-level conversion omitted response 6,
  # silently converting it to NA. Restore ONLY original response 6 after an
  # exact ID match. This is source recovery, not predictor imputation.
  # -------------------------------------------------------------------------
  st322_crosswalk <- c(
    ST322Q01JA = 'st_notifications_off_class',
    ST322Q02JA = 'st_notifications_off_sleep',
    ST322Q03JA = 'st_device_near_home',
    ST322Q04JA = 'st_device_open_class',
    ST322Q06JA = 'st_pressure_online_class',
    ST322Q07JA = 'st_anxious_no_device'
  )
  # Expected matched-student source-code-6 counts established by the
  # independent read-only, 8,096-ID audit on 2026-11-10.
  expected_restored <- c(480L, 475L, 373L, 504L, 1156L, 867L)
  names(expected_restored) <- names(st322_crosswalk)
  
  required_source <- c('CNTSTUID', names(st322_crosswalk))
  raw_st322 <- utils::read.csv(original_st322_csv, check.names=FALSE,
                               stringsAsFactors=FALSE)
  stop_if(any(!required_source %in% names(raw_st322)),
          paste('Original source missing fields:',
                paste(setdiff(required_source, names(raw_st322)), collapse=', ')))
  stop_if(!'student_id' %in% names(df), 'Stage 2 student_id absent during ST322 restoration')
  original_ids <- trimws(as.character(raw_st322$CNTSTUID))
  current_ids <- trimws(as.character(df$student_id))
  stop_if(anyNA(original_ids) || anyNA(current_ids) ||
            anyDuplicated(original_ids) > 0L || anyDuplicated(current_ids) > 0L,
          'ST322 correction requires complete and unique student IDs')
  pos <- match(current_ids, original_ids)
  record('st322_source_id_match', if (!anyNA(pos)) 'PASS' else 'FAIL',
         paste(sum(!is.na(pos)), 'out of', length(pos), 'students matched uniquely'))
  # Cleaned_1 provides an earlier ID FRAME, not verified reasons for exclusion.
  # Linkage establishes how many IDs remain; it cannot identify which cleaning
  # criteria, sample rules, or inherited imputations led to the Stage 2 sample.
  frame_summary <- data.frame(
    source_frame = c('Cleaned_1 pre-transformation source', 'Cleaned_16 Stage 2 source'),
    n_students = c(length(original_ids), length(current_ids)),
    n_unique_student_ids = c(length(unique(original_ids)), length(unique(current_ids))),
    n_ids_excluded_relative_to_cleaned1 = c(NA_integer_,
                                            sum(!original_ids %in% current_ids)),
    n_ids_not_found_in_cleaned1 = c(NA_integer_, sum(!current_ids %in% original_ids)),
    exclusion_reason_verification = c('NOT_INFERRED',
                                      'NOT_ESTABLISHED_HERE: consult original upstream cleaning scripts/logs'),
    stringsAsFactors = FALSE)
  csv(frame_summary, file.path(run_dir, '01c_source_frame_sample_flow.csv'))
  record('sample_id_frame_accounting',
         if (all(current_ids %in% original_ids) &&
             sum(original_ids %in% current_ids) == expected_n_students) 'PASS' else 'FAIL',
         paste('Earlier source IDs:', length(original_ids),
               '| retained:', expected_n_students,
               '| absent from Stage 2:', sum(!original_ids %in% current_ids),
               '| exclusion reasons not inferred'))
  
  st322_audit <- vector('list', length(st322_crosswalk))
  for (i in seq_along(st322_crosswalk)) {
    code <- names(st322_crosswalk)[i]
    v <- unname(st322_crosswalk[i])
    stop_if(!v %in% names(df), paste('Stage 2 ST322 variable missing:', v))
    source_values <- trimws(as.character(raw_st322[[code]][pos]))
    # Retain the original label spellings of the five frequency categories.
    current <- as.character(df[[v]])
    unexpected_codes <- setdiff(unique(source_values[!is.na(source_values)]),
                                c(as.character(1:6), '97', '98', '99'))
    stop_if(length(unexpected_codes) > 0L,
            paste('Unexpected original questionnaire codes in', code, ':',
                  paste(unexpected_codes, collapse=', ')))
    is_six <- !is.na(source_values) & source_values == '6'
    is_skip <- !is.na(source_values) & source_values == '97'
    is_nonresponse <- !is.na(source_values) & source_values %in% c('98', '99')
    stop_if(any(is_six & !is.na(current)),
            paste('Source code 6 was not missing in cleaned input:', v))
    stop_if(any(is_nonresponse & !is.na(current)),
            paste('Original 98/99 must remain NA:', v))
    stop_if(any(is_skip & (is.na(current) | tolower(current) != 'random_skip')),
            paste('Original code 97 not faithfully preserved:', v))
    stop_if(sum(is_six) != unname(expected_restored[code]),
            paste('Source-code-6 count differs from verified audit for', code))
    # Preserve frequencies and skips unchanged; restore only legitimate code 6.
    current[is_six] <- 'Not applicable'
    if (is.factor(df[[v]])) {
      # Not applicable has no ordinal rank relative to frequency codes 1-5.
      df[[v]] <- factor(current,
                        levels=unique(c(levels(df[[v]]), 'Not applicable')),
                        ordered=FALSE)
    } else {
      df[[v]] <- current
    }
    current_after <- as.character(df[[v]])
    stop_if(any(current_after[is_six] != 'Not applicable') ||
              sum(is.na(df[[v]])) != sum(is.na(source_values) | is_nonresponse),
            paste('ST322 restoration or genuine missingness mismatch:', v))
    st322_audit[[i]] <- data.frame(
      original_code=code, cleaned_variable=v,
      source_code6_restored=sum(is_six),
      genuine_na_after=sum(is.na(df[[v]])),
      source_random_skip=sum(is_skip),
      observed_random_skip=sum(!is.na(current_after) &
                                 tolower(current_after) == 'random_skip'),
      observed_not_applicable=sum(!is.na(current_after) &
                                    current_after == 'Not applicable'),
      variable_class=paste(class(df[[v]]), collapse='/'),
      status='PASS', stringsAsFactors=FALSE)
  }
  st322_audit <- do.call(rbind, st322_audit)
  csv(st322_audit, file.path(run_dir, '01b_st322_not_applicable_restoration.csv'))
  record('st322_code6_recovery',
         if (sum(st322_audit$source_code6_restored) == 3855L &&
             sum(st322_audit$genuine_na_after) == 102L &&
             all(st322_audit$source_random_skip ==
                 st322_audit$observed_random_skip)) 'PASS' else 'FAIL',
         paste(sum(st322_audit$source_code6_restored), 'valid Not applicable responses restored;',
               sum(st322_audit$genuine_na_after), 'genuine NA retained;',
               sum(st322_audit$source_random_skip), 'random skips preserved'))
  
  # Return raw questionnaire names via authoritative original PISA codes.
  lookup <- function(codes) {
    j <- match(codes, map$original_variable_name)
    stop_if(anyNA(j), paste('PISA code absent from mapping:',
                            paste(codes[is.na(j)], collapse=', ')))
    out <- map$renamed_variable[j]
    stop_if(anyNA(out) || any(!nzchar(out)), 'Mapping has missing cleaned name')
    stop_if(any(!out %in% names(df)), paste('Questionnaire source columns missing:',
                                            paste(out[!out %in% names(df)], collapse=', ')))
    out
  }
  code_seq <- function(prefix, item_ids) paste0(prefix, sprintf('Q%02dJA', item_ids))
  specifications <- list(
    icdv_ict_enquiry_learning_self = list(codes = code_seq('IC174', 1:10), type = 'frequency', level = 'student'),
    icdv_ict_support_feedback_self = list(codes = code_seq('IC175', c(1,2,3,5)), type = 'frequency', level = 'student'),
    icdv_ict_outside_class_self = list(codes = code_seq('IC176', 1:8), type = 'frequency', level = 'student'),
    scdv_digital_device_policies_self = list(codes = code_seq('SC190', c(1,2,5,6,7,8,9,10,11)), type = 'yes', level = 'school'),
    scdv_diversity_multicultural_views_self = list(codes = code_seq('SC173', 1:6), type = 'frequency', level = 'school'))
  
  # All scores are based on complete observed items, not partial rowMeans.
  # These mappings explicitly use documented five-category frequencies and Yes/No.
  # Unexpected labels trigger an error. No mode, median or skip filling.
  # Cleaned_16 uses abbreviated but semantically equivalent response labels.
  # Preserve their original ordinal meaning; no item-response imputation.
  # Never = 1, once/twice yearly = 2, monthly = 3, weekly = 4, daily = 5.
  frequency_values <- c(
    'never or almost never' = 1, 'never' = 1,
    'about once or twice a year' = 2, 'once/twice a year' = 2,
    'about once or twice a month' = 3, 'once/twice a month' = 3,
    'about once or twice a week' = 4, 'once/twice a week' = 4,
    'every day or almost every day' = 5, 'every day' = 5
  )
  decode <- function(v, type, column_name) {
    x <- tolower(norm(v))
    x[is.na(v)] <- NA_character_
    skips <- x %in% c('valid_skip', 'random_skip', 'valid skip', 'random skip',
                      'no response', 'invalid', 'missing', '')
    x[!is.na(skips) & skips] <- NA_character_
    if (type == 'yes') {
      # Questionnaire SC190: 1=Yes, 2=No.
      vals <- c('yes' = 1, 'no' = 0, '1' = 1, '2' = 0,
                '1 yes' = 1, '2 no' = 0, 'yes (1)' = 1, 'no (2)' = 0)
      y <- as.numeric(unname(vals[x]))
    } else {
      vals <- frequency_values
      y <- as.numeric(unname(vals[x]))
      num <- grepl('^[1-5]$', x) & !is.na(x)
      y[num] <- as.numeric(x[num])
    }
    unknown <- sort(unique(x[!is.na(x) & is.na(y)]))
    stop_if(length(unknown) > 0,
            paste('Unrecognised', type, 'responses in', column_name, ':',
                  paste(utils::head(unknown, 20), collapse = ' | '),
                  '\nSTOP: extend decoding only after verifying questionnaire labels.'))
    y
  }
  composite_audit <- list()
  for (target in names(specifications)) {
    spec <- specifications[[target]]
    cols <- lookup(spec$codes)
    numeric_items <- lapply(cols, function(v) decode(df[[v]], spec$type, v))
    mat <- do.call(cbind, numeric_items)
    complete <- rowSums(!is.na(mat)) == ncol(mat)
    score <- rep(NA_real_, nrow(df))
    score[complete] <- rowMeans(mat[complete, , drop = FALSE])
    stop_if(!all(is.na(score) | (score >= if (spec$type == 'yes') 0 else 1) &
                   (score <= if (spec$type == 'yes') 1 else 5)),
            paste('Out-of-range composite score:', target))
    # Source composites may already be present in Cleaned_16: overwrite ONLY
    # these five audited replacements; never overwrite unrelated columns.
    df[[target]] <- score
    composite_audit[[target]] <- data.frame(
      variable = target, source_codes = paste(spec$codes, collapse=';'),
      source_columns = paste(cols, collapse=';'),
      n_items = ncol(mat), complete_students = sum(complete),
      missing_students = sum(!complete), score_min = suppressWarnings(min(score, na.rm=TRUE)),
      score_max = suppressWarnings(max(score, na.rm=TRUE)),
      level = spec$level, stringsAsFactors = FALSE)
  }
  csv(do.call(rbind, composite_audit), file.path(run_dir, '02_reconstructed_composites.csv'))
  record('corrected_composite_creation', 'PASS', 'Five complete-item composites; no imputation')
  record('output_expected_dimensions',
         if (nrow(df) == expected_n_students && ncol(df) == expected_n_columns) 'PASS' else 'FAIL',
         paste('Reconstructed:', nrow(df), 'x', ncol(df),
               '| expected:', expected_n_students, 'x', expected_n_columns))
  # Demonstrate that all pre-existing Cleaned_16 variables EXCEPT the six
  # deliberately restored ST322 items retain their exact R values and classes.
  originally_renamed <- stats::setNames(renamed, original_column_order)
  intended_st322 <- unname(st322_crosswalk)
  immutable <- setdiff(original_column_order,
                       names(originally_renamed)[originally_renamed %in% intended_st322])
  immutability_audit <- data.frame(
    original_column = immutable,
    stage2_column = unname(originally_renamed[immutable]),
    identical_values_classes_attributes = vapply(immutable, function(nm)
      identical(original_source_df[[nm]], df[[originally_renamed[[nm]]]]),
      logical(1)),
    stringsAsFactors = FALSE)
  csv(immutability_audit, file.path(run_dir, '02b_untouched_source_column_parity.csv'))
  record('all_unmodified_source_columns_unchanged',
         if (all(immutability_audit$identical_values_classes_attributes)) 'PASS' else 'FAIL',
         paste(nrow(immutability_audit), 'untouched Cleaned_16 columns exact-parity checked'))
  new_columns <- setdiff(names(df), unname(renamed))
  record('only_five_new_composite_columns',
         if (setequal(new_columns, names(specifications)) &&
             length(new_columns) == length(specifications)) 'PASS' else 'FAIL',
         paste('New columns:', paste(new_columns, collapse = '; ')))
  
  # Identity & school invariance: source-based values must be identical for
  # students in the same school. This also detects corrupt school joins.
  stop_if(!all(c('student_id', 'school_id') %in% names(df)),
          'student_id and school_id required')
  sid <- as.character(df$student_id)
  school <- as.character(df$school_id)
  record('student_ids_unique', if (!anyNA(sid) && !anyDuplicated(sid)) 'PASS' else 'FAIL',
         paste('Unique student IDs:', length(unique(sid))))
  record('school_count', if (!anyNA(school) && length(unique(school)) == expected_n_schools) 'PASS' else 'FAIL',
         paste('Unique schools:', length(unique(school))))
  school_vars <- c('scdv_digital_device_policies_self',
                   'scdv_diversity_multicultural_views_self',
                   'scdv_internet_connected_computers')
  consistency <- lapply(intersect(school_vars, names(df)), function(v) {
    n_distinct <- vapply(split(df[[v]], school), function(z)
      length(unique(ifelse(is.na(z), '<missing>', as.character(z)))), integer(1))
    data.frame(variable=v, schools_inconsistent=sum(n_distinct > 1L))
  })
  consistency <- do.call(rbind, consistency)
  csv(consistency, file.path(run_dir, '03_school_variable_consistency.csv'))
  record('school_composite_consistency',
         if (all(consistency$schools_inconsistent == 0)) 'PASS' else 'FAIL',
         paste(consistency$variable, consistency$schools_inconsistent, collapse='; '))
  # Stage 2 preparation-level consistency across ALL preserved school fields.
  # This detects corrupt student-school merges; sample-dependent redundancy
  # and low-variance modelling diagnostics belong to later scripts.
  all_school_columns <- grep('^(sc_|scdv_)', names(df), value = TRUE)
  full_school_audit <- do.call(rbind, lapply(all_school_columns, function(v) {
    by_school <- split(df[[v]], school, drop = TRUE)
    distinct <- vapply(by_school, function(z)
      length(unique(ifelse(is.na(z), '<SYSTEM_NA>', as.character(z)))), integer(1))
    data.frame(variable = v, n_schools_checked = length(distinct),
               n_schools_inconsistent = sum(distinct > 1L),
               max_distinct_within_school = max(distinct),
               stringsAsFactors = FALSE)
  }))
  csv(full_school_audit, file.path(run_dir, '03b_all_school_column_consistency.csv'))
  record('all_school_columns_consistent',
         if (nrow(full_school_audit) > 0L &&
             all(full_school_audit$n_schools_inconsistent == 0L)) 'PASS' else 'FAIL',
         paste(nrow(full_school_audit), 'school questionnaire/derived columns checked'))
  
  # Required independent exact parity against the validated Script24 scores.
  # This reference is used ONLY for comparison and supplies no predictor values.
  previous <- readRDS(audited_composite_scores_rds)
  stop_if(!all(c('student_id', 'school_id') %in% names(previous)),
          'Audited score RDS missing IDs')
  prior_id <- as.character(previous$student_id)
  stop_if(anyNA(prior_id) || anyDuplicated(prior_id) > 0L,
          'Audited score RDS must contain unique, nonmissing student IDs')
  pos <- match(sid, prior_id)
  record('audited_score_ids', if (!anyNA(pos) &&
                                  identical(school, as.character(previous$school_id[pos]))) 'PASS' else 'FAIL',
         'Independent reference IDs and school membership match current Stage 2 reconstruction')
  audit_names <- c(
    icdv_ict_enquiry_learning_self = 'icdv_ict_enquiry_learning_stage2_observed_mean',
    icdv_ict_support_feedback_self = 'icdv_ict_support_feedback_stage2_observed_mean',
    icdv_ict_outside_class_self = 'icdv_ict_outside_class_stage2_observed_mean',
    scdv_digital_device_policies_self = 'scdv_digital_device_policies_stage2_yes_proportion',
    scdv_diversity_multicultural_views_self = 'scdv_diversity_multicultural_views_stage2_observed_mean')
  for (name in names(audit_names)) {
    prior <- audit_names[[name]]
    stop_if(!prior %in% names(previous), paste('Audited score missing:', prior))
    a <- df[[name]]
    b <- previous[[prior]][pos]
    equal <- identical(is.na(a), is.na(b)) &&
      all(abs(a[!is.na(a)] - b[!is.na(b)]) < 1e-10)
    record(paste0('audited_score_parity_', name), if (equal) 'PASS' else 'FAIL',
           'Exact NA pattern and score parity versus independent reference')
  }
  # Exact PISA 2022 design-name and numeric-integrity prerequisites.
  # These verify retained design infrastructure, NOT pooled PV/BRR inference.
  col_upper <- toupper(names(df))
  stop_if(anyDuplicated(col_upper) > 0L,
          'Case-insensitive duplicate variable names impede design auditing')
  required_pv <- unlist(lapply(c('MATH','READ','SCIE'), function(z)
    paste0('PV', 1:10, z)), use.names = FALSE)
  required_reps <- paste0('W_FSTURWT', 1:80)
  weight_name <- intersect(c('W_FSTUWT', 'w_fstuwt',
                             'final_student_weight'), names(df))
  record('exact_design_names',
         if (all(required_pv %in% col_upper) &&
             all(required_reps %in% col_upper) && length(weight_name) == 1L) 'PASS' else 'FAIL',
         paste('Expected PVs:', sum(required_pv %in% col_upper), '/30;',
               'replicate weights:', sum(required_reps %in% col_upper), '/80;',
               'final weight:', paste(weight_name, collapse = '; ')))
  actual_pv <- names(df)[match(required_pv, col_upper)]
  actual_reps <- names(df)[match(required_reps, col_upper)]
  actual_design <- c(weight_name, actual_reps, actual_pv)
  role <- c('final_student_weight', rep('BRR_replicate_weight', 80L),
            rep('plausible_value', 30L))
  design_audit <- do.call(rbind, Map(function(v, r) {
    x <- df[[v]]
    numeric <- is.numeric(x)
    finite <- numeric && !anyNA(x) && all(is.finite(x))
    nonnegative <- finite && (r != 'BRR_replicate_weight' || all(x >= 0))
    strictly_positive <- finite &&
      (r != 'final_student_weight' || all(x > 0))
    rep_positive_mass <- finite &&
      (r != 'BRR_replicate_weight' || sum(x) > 0)
    data.frame(variable = v, role = r, class = paste(class(x), collapse = ';'),
               n_na = sum(is.na(x)),
               n_nonfinite = if (numeric) sum(!is.finite(x)) else NA_integer_,
               n_negative = if (numeric) sum(x < 0, na.rm = TRUE) else NA_integer_,
               n_zero = if (numeric) sum(x == 0, na.rm = TRUE) else NA_integer_,
               valid_numeric_design = finite && nonnegative &&
                 strictly_positive && rep_positive_mass,
               stringsAsFactors = FALSE)
  }, actual_design, role))
  csv(design_audit, file.path(run_dir, '04c_pisa_design_value_integrity.csv'))
  record('pisa_design_values_valid',
         if (nrow(design_audit) == 111L &&
             all(design_audit$valid_numeric_design)) 'PASS' else 'FAIL',
         '30 finite PVs, positive final weight, 80 finite/nonnegative BRR replicates with positive mass')
  
  # Preserve factor levels/ordered status for transparent later contrast coding.
  categorical_names <- names(df)[vapply(df, function(x)
    is.factor(x) || is.character(x), logical(1))]
  classes <- do.call(rbind, lapply(categorical_names, function(v) {
    x <- df[[v]]
    data.frame(variable = v, class = paste(class(x), collapse = ';'),
               is_ordered = is.ordered(x),
               n_declared_levels = if (is.factor(x)) length(levels(x)) else NA_integer_,
               n_substantive_levels_observed = length(unique(
                 as.character(x[!is.na(x) &
                                  !tolower(as.character(x)) %in% c('valid_skip', 'random_skip',
                                                                   'missing','no_response','invalid')]))),
               levels = if (is.factor(x)) paste(levels(x), collapse = ' | ') else '',
               stringsAsFactors = FALSE)
  }))
  csv(classes, file.path(run_dir, '04b_factor_character_classes_and_levels.csv'))
  record('categorical_class_audit_written', 'PASS',
         paste(nrow(classes), 'factor/character variables documented; coding decisions deferred'))
  
  # Dataset-wide review output, WITHOUT treating skip strings as ordinary NA.
  assess <- lapply(names(df), function(v) {
    z <- df[[v]]
    w <- if (is.factor(z) || is.character(z)) tolower(norm(z)) else rep('',length(z))
    data.frame(variable=v, class=paste(class(z),collapse='/'),
               n_na=sum(is.na(z)), pct_na=100*mean(is.na(z)),
               valid_skip=sum(w == 'valid_skip',na.rm=TRUE),
               random_skip=sum(w == 'random_skip',na.rm=TRUE),
               n_distinct_nonmissing=length(unique(z[!is.na(z)])),
               stringsAsFactors=FALSE)
  })
  availability <- do.call(rbind, assess)
  csv(availability, file.path(run_dir, '04_variable_missingness_and_skips.csv'))
  record('no_blanket_imputation', 'PASS',
         'No loop replaces missing values in ordinary predictors')
  stop_if(!identical(unname(tools::md5sum(source_path)), source_md5_before),
          'Source Cleaned_16 changed during execution')
  stop_if(!identical(unname(tools::md5sum(mapping_path)), mapping_md5_before),
          'Canonical mapping changed during execution')
  stop_if(!identical(unname(tools::md5sum(original_st322_csv)), st322_source_md5_before),
          'Original ST322 verification CSV changed during execution')
  stop_if(!identical(unname(tools::md5sum(audited_composite_scores_rds)), parity_ref_md5_before),
          'Independent score reference changed during execution')
  if (output_mode == 'verify_existing') {
    stop_if(!identical(unname(tools::md5sum(accepted_v2_rds)), accepted_md5_before),
            'Accepted Stage 2 v2 RDS changed during execution')
  }
  record('all_input_sources_unchanged', 'PASS',
         'Cleaned_16, mapping, Cleaned_1 source, independent score reference and accepted v2 (if used) unchanged')
  record('st307_measurement_hold', 'PASS',
         'ST307 perseverance composite not reconstructed; hold remains a MODEL-SELECTION decision')
  
  # Read-only, exact content verification is the DEFAULT operation.
  # The accepted Stage 2 v2 RDS is never replaced or rewritten in this mode.
  if (output_mode == 'verify_existing') {
    accepted <- readRDS(accepted_v2_rds)
    same <- identical(accepted, df)
    if (!same) {
      observed <- names(accepted)
      missing_in_accepted <- setdiff(names(df), observed)
      extra_in_accepted <- setdiff(observed, names(df))
      shared <- intersect(names(df), observed)
      mismatched <- shared[!vapply(shared, function(nm)
        identical(accepted[[nm]], df[[nm]]), logical(1))]
      diagnostic <- data.frame(
        discrepancy_type = c(rep('missing_in_accepted', length(missing_in_accepted)),
                             rep('extra_in_accepted', length(extra_in_accepted)),
                             rep('differing_column', length(mismatched))),
        variable = c(missing_in_accepted, extra_in_accepted, mismatched),
        stringsAsFactors = FALSE)
      csv(diagnostic, file.path(run_dir, '05b_accepted_v2_discrepancies.csv'))
    }
    record('accepted_v2_exact_R_object_parity', if (same) 'PASS' else 'FAIL',
           paste('Exact in-memory replication versus frozen v2 RDS:', same))
    output_rds <- accepted_v2_rds
    output_csv <- file.path(processed_root, 'pisa2022_stage2_inferential_base_v2.csv')
    output_action <- 'VERIFY_EXISTING_READ_ONLY: accepted v2 RDS/CSV untouched'
  } else {
    # Creating new versions must be EXPLICIT; target names cannot already exist.
    output_rds <- file.path(processed_root,
                            paste0('pisa2022_stage2_inferential_base_', new_version, '.rds'))
    output_csv <- file.path(processed_root,
                            paste0('pisa2022_stage2_inferential_base_', new_version, '.csv'))
    stop_if(file.exists(output_rds) || file.exists(output_csv),
            'Refusing to overwrite an existing Stage 2 dataset/version')
    # Temporary files are placed in the same destination directory. Do not
    # replace the canonical v2 files; a newly-versioned output is deliberate.
    tmp_rds <- tempfile('stage2_rebuild_', tmpdir = processed_root, fileext = '.rds')
    tmp_csv <- tempfile('stage2_rebuild_', tmpdir = processed_root, fileext = '.csv')
    on.exit(unlink(c(tmp_rds, tmp_csv), force = TRUE), add = TRUE)
    saveRDS(df, tmp_rds, version = 3)
    csv(df, tmp_csv)
    stop_if(!identical(readRDS(tmp_rds), df),
            'New RDS temporary file round-trip integrity check failed')
    stop_if(file.exists(output_rds) || file.exists(output_csv),
            'Target version appeared during export; refusing overwrite')
    stop_if(!file.rename(tmp_rds, output_rds), 'Could not publish new RDS')
    if (!file.rename(tmp_csv, output_csv)) {
      unlink(output_rds)
      stop('Could not publish new CSV; removed newly-created RDS', call. = FALSE)
    }
    record('new_version_round_trip_parity',
           if (identical(readRDS(output_rds), df)) 'PASS' else 'FAIL',
           paste('Newly created', new_version, 'RDS matches in-memory reconstruction'))
    output_action <- paste('CREATE_VERSIONED:', new_version, 'new output files only')
  }
  
  # Do not mistake an earlier cleaning/selection step for a choice made here.
  # These are documented provenance limits, not automatic FAIL conditions.
  limitations <- data.frame(
    topic = c('upstream_cleaned16_targeted_imputations',
              'upstream_student_exclusion_reasons',
              'ST260_ST261_routing',
              'RATCMP2_original_derivation',
              'substantive_scale_validity',
              'pisa_inferential_variance_estimation'),
    status = c('INHERITED_NOT_REESTIMATED',
               'NOT_INFERRED_FROM_ID_LINKAGE',
               'NOT_MODIFIED_DEFER_TO_SCRIPT02',
               'NOT_RECONSTRUCTED_HERE',
               'DEFER_TO_PREDICTOR_SUITABILITY',
               'DEFER_TO_DESIGN_BASED_MODELS'),
    required_follow_up = c(
      'Reference original cleaning log and assess sensitivity only if inherited imputed variable is selected',
      'Document criteria from original cleaning scripts or sample-flow audit; do not attribute exclusions without evidence',
      'Apply documented eligibility interpretation if such variables enter a model',
      'Validate only if the variable becomes a selected candidate',
      'Do not infer psychometric validity from computational parity',
      'Use all ten plausible values per outcome and Fay-BRR replicate variance estimation'),
    stringsAsFactors = FALSE)
  csv(limitations, file.path(run_dir, '07_upstream_provenance_and_scope_limitations.csv'))
  
  allchecks <- do.call(rbind, event)
  csv(allchecks, file.path(run_dir, '05_preparation_and_verification_checks.csv'))
  # Maintain the legacy audit filename for readers expecting it.
  csv(allchecks, file.path(run_dir, '05_pre_save_integrity_checks.csv'))
  provenance <- data.frame(
    key = c('script_id','output_mode','output_action','cleaned16_source','cleaned16_md5',
            'mapping_csv','mapping_md5','original_st322_csv','original_st322_md5',
            'independent_score_reference','independent_score_reference_md5',
            'n_original_source_ids','n_current_student_ids','n_source_ids_excluded',
            'restored_st322_not_applicable_total','corrected_composites_n',
            'source_columns_exactly_preserved_n','school_variables_consistency_checked_n',
            'dataset_rds','dataset_rds_md5','dataset_csv_inspection_path',
            'n_student_records','n_schools','n_variables',
            'st307_status','audit_run_dir'),
    value = as.character(c('01_inferential_dataset_preparation_v2.1',
                           output_mode, output_action, source_path, source_md5_before,
                           mapping_path, mapping_md5_before,
                           original_st322_csv, st322_source_md5_before,
                           audited_composite_scores_rds, parity_ref_md5_before,
                           length(original_ids), length(current_ids),
                           sum(!original_ids %in% current_ids),
                           sum(st322_audit$source_code6_restored), length(specifications),
                           nrow(immutability_audit), nrow(full_school_audit),
                           output_rds, unname(tools::md5sum(output_rds)),
                           if (file.exists(output_csv)) output_csv else 'ABSENT_INSPECTION_CSV',
                           nrow(df), length(unique(school)), ncol(df),
                           'HELD_FOR_MEASUREMENT_REVIEW', run_dir)),
    stringsAsFactors = FALSE)
  csv(provenance, file.path(run_dir, '06_provenance_manifest.csv'))
  cat('\nSTAGE 2 SCRIPT 01 COMPLETE:', output_action,
      '\nAccepted / newly versioned RDS:', output_rds,
      '\nStudents:', nrow(df), '| Schools:', length(unique(school)),
      '| Variables:', ncol(df),
      '\nAll checks:', nrow(allchecks), '(',
      sum(allchecks$status == 'PASS'), 'PASS )',
      '\nAudit folder:', run_dir, '\n')
  invisible(list(dataset_rds = output_rds,
                 dataset_csv = if (file.exists(output_csv)) output_csv else NA_character_,
                 output_action = output_action,
                 run_dir = run_dir,
                 checks = allchecks, provenance = provenance))
}

# RUN IN RSTUDIO FROM THE PROJECT ROOT (safe to Source repeatedly):
# Default run reconstructs Stage 2 in memory and checks EXACT parity with the
# already accepted v2 RDS. It writes ONLY timestamped audit/report CSV files.
run_stage2_preparation(output_mode = 'verify_existing')

# To make a genuinely new dataset version in a future, explicit revision ONLY:
# run_stage2_preparation(output_mode = 'create_versioned', new_version = 'v3')
# WARNING: never uncomment both calls in one run; this example is NOT executed.
