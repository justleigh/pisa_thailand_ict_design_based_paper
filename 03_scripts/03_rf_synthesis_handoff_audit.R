# =============================================================================
# SCRIPT 03 — RF SYNTHESIS HANDOFF AUDIT (Stage 2 / Paper 2; refined v1.1)
# =============================================================================
# PURPOSE
#   Create an auditable, read-only bridge from the COMPLETED exploratory Random
#   Forest (RF) synthesis to subsequent design-based inferential / multilevel
#   candidate-predictor planning for PISA 2022 Thailand.
#
#   Script 01: reproduce and verify the accepted Stage 2 v2 dataset (complete).
#   Script 02: design readiness, missingness, routing, decision register (complete).
#   Script 03: independently validate and consolidate HISTORICAL RF evidence.
#   Script 04: theory-/mapping-enriched candidate predictor table (NEXT).
#   Script 05: predictor suitability, redundancy, collinearity, coding (LATER).
#   Script 06: researcher-approved regression specifications (LATER).
#   Subsequent: model-specific joint availability, design-based PV/BRR analysis,
#   complementary multilevel modelling, moderation, and sensitivity tests.
#
# ACADEMIC BOUNDARIES
#   - Historical RF importance/rank/recurrence are EXPLORATORY predictive
#     salience; they are NOT adjusted regression effects, directional effects,
#     causal results, statistical tests, or survey-design-based inference.
#   - RF output TABLE occurrence counts are NOT independent RF replications.
#   - Old RF scores were calculated on historical RF-era data. Five corrected
#     Stage 2 researcher composites have DIFFERENT values under the same names;
#     this script NEVER claims the old RF scores were recomputed or revalidated.
#   - The 274-variable inventory has researcher-approved block, measurement
#     level, learning-context classifications. These are NOT inferred by keywords
#     or overwritten. No predictor is approved/excluded by RF score alone.
#   - The held ST307 composite remains historically traceable but unavailable
#     for Stage 2 primary modelling. SC175, SC178 and IC174 caveats persist.
#   - Structural valid_skip / planned random_skip are not ordinary item NA.
#     This script performs NO imputation, recoding, variable selection, regression,
#     multilevel models, PV pooling, or BRR-Fay estimation.
#   - Existing Stage 2 .rds/.csv, metadata, RF sources, decision register and
#     Scripts 01/02 outputs are READ ONLY. Output is a unique run folder.
#
# IMPORTANT NAME RECONCILIATION
#   The canonical mapping legitimately repeats several ORIGINAL codes for
#   historical and researcher-derived variants (e.g., ICTENQ, PERSEVAGR).
#   Resolve exact approved CLEANED names first, then exact ORIGINAL PISA codes
#   from the approved 274-inventory (unique). NEVER automatically equate a
#   historical alias with a corrected _self composite solely by PISA code.
#
# RUN FROM PROJECT ROOT
#   source('scripts/.../03_rf_synthesis_handoff_audit.R')
#   or call run_stage2_rf_handoff() after editing the defaults below.
#
# Dependencies: base R (including utils/tools/stats). No packages installed.
# The expected RF filenames are inherited from the verified old b02 methodology.
# Missing supporting RF sources cause a documented REVIEW, not silent success.
# Refined v1.1: explicit ambiguous-code holds; stratified RF evidence export;
# slice-coverage qualifiers; stronger source and metric integrity checks.
# Source paths and all upstream data remain unchanged.
# =============================================================================

run_stage2_rf_handoff <- function(
    data_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2.rds',
    candidate_csv = 'data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    decision_register_csv = 'data/private/metadata/2022/stage2_missingness_decision_register.csv',
    script02_root = 'output/private/inferential_modeling/2022/stage2_missingness_audit_v2',
    rf_synthesis_dir = 'output/private/exploratory_data_analysis/2022/random_forests/rf_synthesis_outputs',
    output_root = 'output/private/inferential_modeling/2022/rf_synthesis_handoff',
    expected_n = 8096L,
    expected_schools = 279L,
    expected_columns = 1099L,
    expected_candidates = 274L,
    expected_missing_candidate = 'stdv_perseverance_agreement_self',
    expected_decision_rows = 72L,
    require_all_rf_sources = TRUE
) {
  fail <- function(...) stop(paste0(...), call. = FALSE)
  is_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  as_txt <- function(x) as.character(x)
  safe_basename <- function(x) basename(as.character(x))
  needed <- c(data_rds, candidate_csv, mapping_csv, decision_register_csv)
  absent <- needed[!file.exists(needed)]
  if (length(absent)) fail('Required input file(s) not found:\n',
                           paste('  ', absent, collapse='\n'),
                           '\nRun from the project root and check the paths.')
  if (!dir.exists(rf_synthesis_dir))
    fail('RF synthesis directory not found: ', rf_synthesis_dir,
         '\nDo not substitute old b02 audit outputs for original RF sources.')
  if (!dir.exists(script02_root))
    fail('Script 02 audit root not found: ', script02_root,
         '\nRun the accepted refined Script 02 first.')
  
  source_paths <- c(dataset=data_rds, candidate_inventory=candidate_csv,
                    canonical_mapping=mapping_csv,
                    decision_register=decision_register_csv)
  source_md5_before <- unname(tools::md5sum(source_paths))
  names(source_md5_before) <- names(source_paths)
  if (anyNA(source_md5_before)) fail('Unable to checksum one or more required inputs.')
  # Do not silently pick among similarly named metadata files: exact paths are
  # authoritative, and their MD5s must match the ACCEPTED Script 02 audit.
  
  dir.create(output_root, recursive=TRUE, showWarnings=FALSE)
  run_id <- paste0('run_',format(Sys.time(),'%Y%m%d_%H%M%S'),
                   '_pid',Sys.getpid())
  run_dir <- file.path(output_root,run_id)
  if (dir.exists(run_dir) ||
      !dir.create(run_dir, recursive=FALSE, showWarnings=FALSE))
    fail('Could not create a unique output directory: ',run_dir)
  write_csv <- function(x,filename) {
    utils::write.csv(x,file.path(run_dir,filename),row.names=FALSE,
                     na='',fileEncoding='UTF-8')
  }
  read_csv <- function(path,required=TRUE) {
    if (!file.exists(path)) {
      if (required) fail('Missing required CSV: ',path)
      return(NULL)
    }
    z <- tryCatch(utils::read.csv(path,stringsAsFactors=FALSE,
                                  check.names=FALSE,na.strings=c('','NA'),
                                  fileEncoding='UTF-8-BOM'),
                  error=function(e) fail('Cannot read CSV ',path,': ',
                                         conditionMessage(e)))
    if (anyDuplicated(names(z))) fail('Duplicate CSV column names: ',path)
    z
  }
  require_cols <- function(x,cols,where) {
    miss <- setdiff(cols,names(x))
    if (length(miss)) fail(where,' lacks required column(s): ',
                           paste(miss,collapse=', '))
  }
  named_md5 <- function(p) {
    x <- unname(tools::md5sum(p))
    if (!length(x) || anyNA(x)) fail('MD5 failed for: ',paste(p,collapse='; '))
    as.character(x)
  }
  mkempty <- function(...) data.frame(...,stringsAsFactors=FALSE)
  checks <- list()
  add_check <- function(check,status,detail) {
    checks[[length(checks)+1L]] <<- data.frame(check=check,status=status,
                                               detail=as.character(detail),stringsAsFactors=FALSE)
  }
  current_checks <- function() if(length(checks)) do.call(rbind,checks) else
    mkempty(check=character(),status=character(),detail=character())
  
  # ---------------------------------------------------------------------------
  # 1. Link to the most recent SUCCESSFUL Script 02 run with exactly matching
  #    input checksums. DO NOT accept a stale audit merely by folder naming.
  # ---------------------------------------------------------------------------
  audit_dirs <- list.dirs(script02_root,recursive=FALSE,full.names=TRUE)
  audit_dirs <- audit_dirs[grepl('^run_',basename(audit_dirs))]
  audit_dirs <- audit_dirs[order(basename(audit_dirs),decreasing=TRUE)]
  prior_audit <- NULL
  prior_notes <- character(0)
  for (d in audit_dirs) {
    req <- c('00_input_provenance_manifest.csv','03_rf_candidate_missingness_review.csv',
             '16_audit_checks.csv','18_verified_script01_linkage.csv',
             '24_decision_register_completion_summary.csv',
             '25_pre_modelling_readiness_decision.csv')
    if (!all(file.exists(file.path(d,req)))) next
    manifest <- tryCatch(read_csv(file.path(d,req[1])),error=function(e) NULL)
    status <- tryCatch(read_csv(file.path(d,req[6])),error=function(e) NULL)
    audit_checks <- tryCatch(read_csv(file.path(d,req[3])),error=function(e) NULL)
    completion <- tryCatch(read_csv(file.path(d,req[5])),error=function(e) NULL)
    linkage <- tryCatch(read_csv(file.path(d,req[4])),error=function(e) NULL)
    if (is.null(manifest) || is.null(status) || is.null(audit_checks) ||
        is.null(completion) || is.null(linkage)) next
    if (!all(c('key','value') %in% names(manifest)) ||
        anyDuplicated(manifest$key)) next
    kv <- stats::setNames(as_txt(manifest$value),as_txt(manifest$key))
    check_md5 <- isTRUE(identical(kv[['dataset_md5']],source_md5_before[['dataset']])) &&
      isTRUE(identical(kv[['candidate_md5']],source_md5_before[['candidate_inventory']])) &&
      isTRUE(identical(kv[['mapping_md5']],source_md5_before[['canonical_mapping']])) &&
      isTRUE(identical(kv[['decision_register_md5']],source_md5_before[['decision_register']]))
    check_paths <- all(c('dataset_rds','candidate_inventory','mapping_csv',
                         'decision_register_csv') %in% names(kv)) &&
      all(vapply(list(c(kv[['dataset_rds']],data_rds),
                      c(kv[['candidate_inventory']],candidate_csv),
                      c(kv[['mapping_csv']],mapping_csv),
                      c(kv[['decision_register_csv']],decision_register_csv)),
                 function(p) all(file.exists(p)) &&
                   identical(normalizePath(p[1],winslash='/',mustWork=TRUE),
                             normalizePath(p[2],winslash='/',mustWork=TRUE)),logical(1)))
    check_status <- nrow(status)==1L && 'status' %in% names(status) &&
      identical(as_txt(status$status[1]),
                'PROCEED_TO_SCRIPT03_RF_HANDOFF_WITH_DOCUMENTED_CANDIDATE_REVIEWS')
    check_audit <- all(c('check','status') %in% names(audit_checks)) &&
      !anyNA(audit_checks$status) &&
      !any(audit_checks$status == 'FAIL') &&
      any(audit_checks$check=='script01_28_pass_dataset_and_mapping_md5' &
            audit_checks$status=='PASS')
    check_register <- all(c('n_register_rows','n_with_researcher_decision',
                            'n_without_researcher_decision',
                            'n_unexpected_candidate_names') %in% names(completion)) &&
      nrow(completion)==1L && completion$n_register_rows[1]==expected_decision_rows &&
      completion$n_with_researcher_decision[1]==expected_decision_rows &&
      completion$n_without_researcher_decision[1]==0L &&
      completion$n_unexpected_candidate_names[1]==0L
    check_linkage <- 'linkage_status' %in% names(linkage) &&
      nrow(linkage)==1L &&
      identical(as_txt(linkage$linkage_status[1]),
                'MATCHED_VERIFIED_SCRIPT01_V2_1')
    if (check_md5 && check_paths && check_status && check_audit &&
        check_register && check_linkage) {
      prior_audit <- list(directory=d,manifest=manifest,status=status,
                          checks=audit_checks,completion=completion,
                          linkage=linkage)
      break
    }
    prior_notes <- c(prior_notes,paste(basename(d),
                                       'did not satisfy checksum/path/readiness/register linkage'))
  }
  if (is.null(prior_audit)) {
    write_csv(mkempty(audit_run_checked=paste(basename(audit_dirs),collapse='; '),
                      reason='No audit run matches ALL four current input MD5s, with 72 documented decisions and verified Script 01 linkage.'),
              '01_script02_linkage_failure.csv')
    fail('No verified Script 02 run matches the CURRENT Stage 2 RDS, inventory, ',
         'mapping AND final decision register. Rerun Script 02 on the saved ',
         'register, then rerun Script 03. See ',run_dir)
  }
  write_csv(mkempty(script02_run=prior_audit$directory,
                    dataset_md5=source_md5_before[['dataset']],
                    inventory_md5=source_md5_before[['candidate_inventory']],
                    mapping_md5=source_md5_before[['canonical_mapping']],
                    decision_register_md5=source_md5_before[['decision_register']],
                    script01_linkage='MATCHED_VERIFIED_SCRIPT01_V2_1',
                    documented_decisions=prior_audit$completion$n_with_researcher_decision[1],
                    readiness_status=prior_audit$status$status[1]),
            '01_verified_script02_linkage.csv')
  add_check('exact_current_script02_provenance','PASS',
            paste('Matched:',prior_audit$directory))
  
  # ---------------------------------------------------------------------------
  # 2. Minimal data/inventory verification (full audit belongs to Script 02).
  # ---------------------------------------------------------------------------
  data <- readRDS(data_rds)
  cand <- read_csv(candidate_csv)
  map <- read_csv(mapping_csv)
  reg <- read_csv(decision_register_csv)
  s02 <- read_csv(file.path(prior_audit$directory,
                            '03_rf_candidate_missingness_review.csv'))
  if (!inherits(data,'data.frame') || anyDuplicated(names(data)))
    fail('Stage 2 dataset is not a uniquely named data.frame.')
  require_cols(cand,c('original_pisa_code','cleaned_variable','measurement_level',
                      'learning_context','approved_working_primary_block','description'),
               'Approved 274-variable inventory')
  require_cols(map,c('original_variable_name','renamed_variable'),'Canonical map')
  require_cols(reg,c('cleaned_variable','researcher_decision',
                     'researcher_rationale','decision_date','primary_model_disposition',
                     'researcher_approval','required_follow_up'),'Decision register')
  require_cols(s02,c('cleaned_variable','present_in_stage2','variable_class',
                     'pct_system_na','n_valid_skip','n_random_skip','pct_strict_unavailable'),
               'Script 02 candidate audit')
  if (nrow(data)!=expected_n || ncol(data)!=expected_columns ||
      !all(c('student_id','school_id') %in% names(data)) ||
      length(unique(data$school_id))!=expected_schools)
    fail('Stage 2 size, identifiers, or school count differ from verified baseline.')
  if (nrow(cand)!=expected_candidates || anyNA(cand$cleaned_variable) ||
      anyDuplicated(cand$cleaned_variable) ||
      anyDuplicated(cand$original_pisa_code))
    fail('Approved inventory must have exactly 274 unique cleaned and original codes.')
  if (anyDuplicated(map$renamed_variable) || anyNA(map$renamed_variable))
    fail('Canonical renamed_variable mapping is not uniquely keyed.')
  if (nrow(s02)!=nrow(cand) || anyDuplicated(s02$cleaned_variable) ||
      !setequal(s02$cleaned_variable,cand$cleaned_variable))
    fail('Script 02 candidate audit does not match the approved inventory.')
  if (nrow(reg)!=expected_decision_rows || anyDuplicated(reg$cleaned_variable))
    fail('The final researcher-controlled decision register does not match the verified audit.')
  approved_levels <- c('Student level'=139L,'School level'=135L)
  approved_blocks <- c('1'=28L,'2'=12L,'3'=20L,'4'=5L,
                       '5'=61L,'6'=26L,'7'=122L)
  b <- sub('^RF-informed Block ([1-7]):.*$','\\1',
           as.character(cand$approved_working_primary_block))
  lev <- table(cand$measurement_level); blocks <- table(b)
  if (!setequal(names(lev),names(approved_levels)) ||
      !identical(as.integer(lev[names(approved_levels)]),
                 as.integer(approved_levels)) ||
      !setequal(names(blocks),names(approved_blocks)) ||
      !identical(as.integer(blocks[names(approved_blocks)]),
                 as.integer(approved_blocks)))
    fail('Approved 274-variable level/block counts changed since Script 02.')
  expected_absent <- setdiff(cand$cleaned_variable,names(data))
  if (!setequal(expected_absent,expected_missing_candidate) ||
      length(expected_absent)!=1L)
    fail('Unexpected unavailable candidate(s): ',
         paste(expected_absent,collapse='; '))
  mpos <- match(cand$cleaned_variable,map$renamed_variable)
  if (anyNA(mpos) ||
      !all(as_txt(cand$original_pisa_code)==
           as_txt(map$original_variable_name[mpos])))
    fail('Approved original-to-cleaned variable-name crosswalk changed.')
  ic174 <- match('icdv_ict_enquiry_learning_self',cand$cleaned_variable)
  if (is.na(ic174) ||
      !grepl('cross.context',cand$learning_context[ic174],ignore.case=TRUE) ||
      !grepl('Block 3:',cand$approved_working_primary_block[ic174],fixed=TRUE))
    fail('IC174 approved cross-context / Block 3 classification changed.')
  add_check('verified_274_candidate_inventory','PASS',
            '274 mapped; 273 present; held ST307 absent; seven approved working blocks')
  
  # Prepared output scaffold; never use the audit to update these inputs.
  approved <- cand
  pos02 <- match(approved$cleaned_variable,s02$cleaned_variable)
  stage2_cols <- c('present_in_stage2','variable_class','pct_system_na',
                   'n_valid_skip','n_random_skip','n_other_labelled_nonresponse',
                   'pct_strict_unavailable','weighted_pct_strict_available',
                   'n_raw_95_97_98_99_to_verify')
  for (col in intersect(stage2_cols,names(s02)))
    approved[[paste0('script02_',col)]] <- s02[[col]][pos02]
  posreg <- match(approved$cleaned_variable,reg$cleaned_variable)
  for (col in c('researcher_decision','researcher_rationale',
                'decision_date','primary_model_disposition',
                'researcher_approval','required_follow_up'))
    approved[[paste0('register_',col)]] <- reg[[col]][posreg]
  approved$stage2_absent_expected_hold <-
    approved$cleaned_variable==expected_missing_candidate
  
  # ---------------------------------------------------------------------------
  # 3. Original RF evidence source manifest and column-structure checks.
  # ---------------------------------------------------------------------------
  rf_names <- c(
    'rf_candidate_predictors_scored.csv',
    'rf_one_page_synthesis_table_full.csv',
    'rf_one_page_synthesis_table_top40.csv',
    'rf_convergence_map_topk.csv',
    'rf_framework_sensitive_topk.csv',
    'rf_context_shift_topk.csv',
    'rf_interaction_candidates.csv',
    'rf_location_summary_audit_all_slices.csv',
    'rf_outcome_specific_candidates_all.csv',
    'rf_outcome_specific_candidates_top.csv',
    'rf_context_specific_candidates_all.csv',
    'rf_context_specific_candidates_top.csv',
    'rf_framework_specific_candidates_all.csv',
    'rf_framework_specific_candidates_top.csv'
  )
  core_names <- rf_names[1:3]
  rf_paths <- file.path(rf_synthesis_dir,rf_names)
  source_exists <- file.exists(rf_paths)
  source_hash_before <- rep(NA_character_,length(rf_paths))
  source_hash_before[source_exists] <- named_md5(rf_paths[source_exists])
  rf_data <- setNames(vector('list',length(rf_names)),rf_names)
  read_errors <- character(0)
  for (i in seq_along(rf_names)) {
    if (!source_exists[i]) next
    rf_data[i] <- list(tryCatch(read_csv(rf_paths[i]),
                                error=function(e){read_errors <<- c(read_errors,paste(rf_names[i],
                                                                                      conditionMessage(e)));NULL}))
  }
  expected_schema <- list(
    'rf_candidate_predictors_scored.csv'=c('variable','candidate_score',
                                           'best_rank_any','max_importance_any','n_topk_slices'),
    'rf_one_page_synthesis_table_full.csv'=c('variable','candidate_score',
                                             'carry_forward_rationale'),
    'rf_one_page_synthesis_table_top40.csv'=c('variable','candidate_score',
                                              'carry_forward_rationale'),
    'rf_convergence_map_topk.csv'='variable',
    'rf_framework_sensitive_topk.csv'='variable',
    'rf_context_shift_topk.csv'='variable',
    'rf_interaction_candidates.csv'=c('A','B'),
    'rf_location_summary_audit_all_slices.csv'=c('variable',
                                                 'topk_n_slices_eligible','topk_n_slices_small',
                                                 'any_small_slice_support','min_n_in_slice_topk'),
    'rf_outcome_specific_candidates_all.csv'='variable',
    'rf_outcome_specific_candidates_top.csv'=c('variable','outcome_focus'),
    'rf_context_specific_candidates_all.csv'='variable',
    'rf_context_specific_candidates_top.csv'=c('variable','context_focus'),
    'rf_framework_specific_candidates_all.csv'='variable',
    'rf_framework_specific_candidates_top.csv'=c('variable','framework_focus')
  )
  schema_rows <- list()
  for (nm in names(expected_schema)) {
    tab <- rf_data[[nm]]
    schema_rows[[length(schema_rows)+1L]] <- data.frame(
      source_file=nm,required_column=expected_schema[[nm]],
      present=if(is.null(tab)) FALSE else expected_schema[[nm]] %in% names(tab),
      stringsAsFactors=FALSE)
  }
  schema <- do.call(rbind,schema_rows)
  write_csv(schema,'03_rf_required_column_audit.csv')
  rf_inventory <- data.frame(source_file=rf_names,
                             source_role=ifelse(rf_names %in% core_names,'core','supporting'),
                             path=rf_paths,exists=source_exists,
                             read_ok=vapply(rf_data,function(z)!is.null(z),logical(1)),
                             n_rows=vapply(rf_data,function(z)if(is.null(z)) NA_integer_ else nrow(z),integer(1)),
                             n_columns=vapply(rf_data,function(z)if(is.null(z)) NA_integer_ else ncol(z),integer(1)),
                             md5_at_start=source_hash_before,
                             stringsAsFactors=FALSE)
  rf_inventory$nonempty <- !is.na(rf_inventory$n_rows) &
    rf_inventory$n_rows > 0L
  rf_inventory$required_columns_present <- vapply(rf_names,function(nm){
    z <- schema[schema$source_file==nm,,drop=FALSE]
    if(!nrow(z)) TRUE else all(z$present)
  },logical(1))
  rf_inventory$columns_available <- vapply(rf_data,function(z){
    if(is.null(z)) '' else paste(names(z),collapse='; ')
  },character(1))
  write_csv(rf_inventory,'02_rf_synthesis_source_inventory.csv')
  n_core_errors <- sum(!rf_inventory$read_ok[rf_inventory$source_role=='core'] |
                         !rf_inventory$nonempty[rf_inventory$source_role=='core'] |
                         !rf_inventory$required_columns_present[rf_inventory$source_role=='core'])
  n_supporting_errors <- sum(!rf_inventory$read_ok[rf_inventory$source_role=='supporting'] |
                               !rf_inventory$nonempty[rf_inventory$source_role=='supporting'] |
                               !rf_inventory$required_columns_present[rf_inventory$source_role=='supporting'])
  add_check('three_core_rf_sources_and_schemas',
            if(n_core_errors==0L) 'PASS' else 'FAIL',
            paste(n_core_errors,'core source errors'))
  add_check('all_fourteen_rf_sources_and_schemas',
            if(n_supporting_errors==0L) 'PASS' else 'REVIEW',
            paste(n_supporting_errors,'supporting source errors'))
  if (n_core_errors>0L) {
    write_csv(current_checks(),'13_handoff_checks.csv')
    fail('Required core RF synthesis sources are absent/unreadable/invalid. ',
         'Review 02 and 03 CSVs in ',run_dir)
  }
  
  # Extra RF evidence is inventoried, never silently folded into comparable
  # per-variable metrics without verifying its own denominator and definition.
  other_rf <- setdiff(list.files(rf_synthesis_dir,pattern='\\.csv$',
                                 ignore.case=TRUE),rf_names)
  other_rf <- other_rf[grepl('valid|stabil|sensitiv|oob|rank|cov|test',
                             other_rf,ignore.case=TRUE)]
  more_paths <- file.path(rf_synthesis_dir,other_rf)
  additional <- data.frame(source_file=other_rf,path=more_paths,
                           md5=if(length(more_paths)) named_md5(more_paths) else character(0),
                           status=rep('ADDITIONAL_RF_EVIDENCE_NOT_AUTOMATICALLY_JOINED',length(other_rf)),
                           stringsAsFactors=FALSE)
  write_csv(additional,'02b_additional_validation_stability_evidence_inventory.csv')
  
  # ---------------------------------------------------------------------------
  # 4. Reconcile each source variable EXACTLY. The 274 approved original codes
  #    are uniquely keyed even when canonical mapping contains parallel aliases.
  # ---------------------------------------------------------------------------
  approved_cleaned <- as_txt(cand$cleaned_variable)
  approved_original <- as_txt(cand$original_pisa_code)
  canonical_cleaned <- as_txt(map$renamed_variable)
  canonical_original <- as_txt(map$original_variable_name)
  resolve_one <- function(v) {
    if (length(v)!=1L || is_blank(v))
      return(c(variable=NA_character_,resolution='BLANK_SOURCE_VARIABLE'))
    v <- as_txt(v)
    k <- match(v,approved_cleaned)
    if (!is.na(k)) return(c(variable=approved_cleaned[k],
                            resolution='EXACT_APPROVED_CLEANED_NAME'))
    k <- match(v,approved_original)
    if (!is.na(k)) {
      # ORIGINAL codes are not always unique across historical/OECD and
      # researcher-built versions in the canonical mapping. The approved
      # inventory alone is insufficient to disambiguate such a raw code.
      # An exact approved CLEANED name above is always unambiguous.
      if (sum(canonical_original == v,na.rm=TRUE)>1L)
        return(c(variable=NA_character_,
                 resolution='AMBIGUOUS_ORIGINAL_CODE_REQUIRES_CROSSWALK'))
      return(c(variable=approved_cleaned[k],
               resolution='EXACT_UNAMBIGUOUS_APPROVED_ORIGINAL_CODE'))
    }
    k <- match(v,canonical_cleaned)
    if (!is.na(k)) return(c(variable=NA_character_,
                            resolution='CANONICAL_CLEANED_ALIAS_NOT_IN_APPROVED_274'))
    hits <- which(canonical_original==v)
    if (length(hits)==1L)
      return(c(variable=NA_character_,
               resolution='CANONICAL_ORIGINAL_OUTSIDE_APPROVED_274'))
    if (length(hits)>1L)
      return(c(variable=NA_character_,
               resolution='AMBIGUOUS_CANONICAL_ORIGINAL_OUTSIDE_APPROVED_274'))
    c(variable=NA_character_,resolution='NO_EXACT_NAME_MATCH')
  }
  cache <- new.env(hash=TRUE,parent=emptyenv())
  resolve <- function(x) {
    x <- as_txt(x)
    out <- matrix(NA_character_,nrow=length(x),ncol=2L,
                  dimnames=list(NULL,c('approved_variable','resolution_status')))
    for (j in seq_along(x)) {
      key <- if(is.na(x[j])) '\001MISSING\001' else paste0('v_',x[j])
      if (!exists(key,envir=cache,inherits=FALSE))
        assign(key,resolve_one(x[j]),envir=cache)
      out[j,] <- get(key,envir=cache,inherits=FALSE)
    }
    data.frame(approved_variable=out[,1],resolution_status=out[,2],
               stringsAsFactors=FALSE)
  }
  occurrence_parts <- list()
  for (nm in rf_names) {
    z <- rf_data[[nm]]
    if (is.null(z) || !'variable' %in% names(z)) next
    mapped <- resolve(z$variable)
    focus_cols <- c('outcome_focus','context_focus','framework_focus',
                    'slice','learning_context','framework','outcome')
    out <- data.frame(source_file=nm,source_row=seq_len(nrow(z)),
                      rf_source_variable=as_txt(z$variable),
                      approved_variable=mapped$approved_variable,
                      resolution_status=mapped$resolution_status,stringsAsFactors=FALSE)
    for (fc in focus_cols)
      out[[fc]] <- if(fc %in% names(z)) as_txt(z[[fc]]) else
        rep(NA_character_,nrow(z))
    occurrence_parts[[length(occurrence_parts)+1L]] <- out
  }
  occurrences <- if(length(occurrence_parts)) do.call(rbind,occurrence_parts)
  else mkempty(source_file=character(),source_row=integer(),
               rf_source_variable=character(),approved_variable=character(),
               resolution_status=character())
  write_csv(occurrences,'04_rf_source_variable_occurrences_UNFILTERED.csv')
  unresolved <- occurrences[is.na(occurrences$approved_variable),,drop=FALSE]
  write_csv(unresolved,'04b_unmatched_or_historical_aliases_REVIEW.csv')
  # Canonical mapping can contain original-code duplicates for historical
  # excluded and researcher-built variants. Explicitly expose those aliases.
  dup_codes <- unique(canonical_original[duplicated(canonical_original) |
                                           duplicated(canonical_original,fromLast=TRUE)])
  alias_audit <- map[canonical_original %in% dup_codes,
                     c('original_variable_name','renamed_variable'),drop=FALSE]
  alias_audit$in_approved_274 <-
    alias_audit$renamed_variable %in% approved_cleaned
  write_csv(alias_audit,'04c_duplicate_original_codes_historical_aliases.csv')
  # The two all-variable RF summaries should each cover the COMPLETE original
  # approved inventory; the top-40 summary should have exactly 40 distinct
  # entries drawn from those summaries. Do not silently interpret omissions.
  core_coverage_checks <- list()
  for (nm in core_names) {
    z <- rf_data[[nm]]
    x <- occurrences[occurrences$source_file==nm,,drop=FALSE]
    v <- x$approved_variable[!is.na(x$approved_variable)]
    expected_count <- if (nm=='rf_one_page_synthesis_table_top40.csv') 40L else expected_candidates
    unique_cleaned <- length(unique(v))
    unmapped <- sum(is.na(x$approved_variable))
    duplicated <- anyDuplicated(v)>0L
    core_coverage_checks[[length(core_coverage_checks)+1L]] <-
      data.frame(source_file=nm,expected_unique_approved=expected_count,
                 actual_raw_rows=if(is.null(z)) NA_integer_ else nrow(z),
                 actual_unique_approved=unique_cleaned,n_unresolved_rows=unmapped,
                 has_duplicate_resolved_names=duplicated,
                 passed=length(v)==expected_count && unique_cleaned==expected_count &&
                   unmapped==0L && !duplicated,
                 stringsAsFactors=FALSE)
  }
  core_coverage <- do.call(rbind,core_coverage_checks)
  write_csv(core_coverage,'04d_core_RF_coverage_integrity.csv')
  if (!all(core_coverage$passed)) {
    add_check('complete_unique_core_RF_summary_coverage','FAIL',
              'Core scored/full must each map to 274 distinct candidates; top40 to 40.')
    write_csv(current_checks(),'13_handoff_checks.csv')
    fail('RF core summaries contain missing/ambiguous/duplicate entries. ',
         'Review 04b and 04d outputs in ',run_dir)
  }
  top_v <- unique(occurrences$approved_variable[
    occurrences$source_file=='rf_one_page_synthesis_table_top40.csv'])
  full_v <- unique(occurrences$approved_variable[
    occurrences$source_file=='rf_one_page_synthesis_table_full.csv'])
  scored_v <- unique(occurrences$approved_variable[
    occurrences$source_file=='rf_candidate_predictors_scored.csv'])
  if (!all(top_v %in% full_v) || !setequal(full_v,scored_v))
    fail('RF top40/full/scored candidate sets conflict; inspect original sources.')
  add_check('complete_unique_core_RF_summary_coverage','PASS',
            'Full and scored each cover 274 approved variables; top40 contains 40 of them')
  
  source_presence <- if (nrow(occurrences)) {
    x <- occurrences[!is.na(occurrences$approved_variable),,drop=FALSE]
    if(nrow(x)) stats::aggregate(source_file~approved_variable,x,
                                 function(z)length(unique(z))) else
                                   mkempty(approved_variable=character(),source_file=integer())
  } else mkempty(approved_variable=character(),source_file=integer())
  names(source_presence)[names(source_presence)=='source_file'] <- 'n_rf_output_tables'
  # This count measures TABLE coverage, not RF recurrence.
  add_check('exact_RF_name_resolution_audited','PASS',
            paste(nrow(occurrences),'source rows;',nrow(unresolved),
                  'unmatched/alias rows preserved for review'))
  
  # ---------------------------------------------------------------------------
  # 5. Consolidate available source-supplied metrics, with full provenance.
  #    Never silently average or overwrite conflicting RF metrics.
  # ---------------------------------------------------------------------------
  metric_names <- c('candidate_score','best_rank_any','max_importance_any',
                    'n_topk_slices','n_outcomes_topk','n_framework_groups_topk',
                    'n_contexts_topk','any_top1','any_top3','global_baseline_score',
                    'peak_bonus','breadth_bonus','importance_bonus',
                    'max_imp_global_all_any_outcome','max_imp_global_in_any_outcome',
                    'max_imp_global_out_any_outcome','appears_global_all',
                    'appears_global_in','appears_global_out','topk_frameworks_robust',
                    'topk_contexts_robust','mechanism_profile','pisa_profile',
                    'pisa_ict_in_profile','pisa_ict_out_profile','mlftau_profile',
                    'carry_forward_rationale')
  extract_metrics <- function(file,tag) {
    z <- rf_data[[file]]
    if (is.null(z)) return(mkempty(approved_variable=character()))
    if (!'variable' %in% names(z))
      fail('Core source variable column absent: ',file)
    names_mapped <- resolve(z$variable)
    all <- data.frame(approved_variable=names_mapped$approved_variable,
                      z[,intersect(metric_names,names(z)),drop=FALSE],
                      stringsAsFactors=FALSE,check.names=FALSE)
    all <- all[!is.na(all$approved_variable),,drop=FALSE]
    # Core sources are per-variable summaries. Duplicates are NOT resolved by
    # distinct(.keep_all=TRUE): they invalidate an unambiguous metrics handoff.
    if (anyDuplicated(all$approved_variable))
      fail('Core RF source ',file,' has duplicate entries for approved variable(s): ',
           paste(unique(all$approved_variable[duplicated(all$approved_variable)]),
                 collapse='; '))
    names(all)[-1] <- paste0(tag,'_',names(all)[-1])
    all
  }
  # Verify values in the historical RF metrics, not merely column names.
  # This does not assert sampling-design validity or independent validation.
  metric_validity <- list()
  for (nm in core_names) {
    z <- rf_data[[nm]]
    for (field in intersect(c('candidate_score','best_rank_any',
                              'max_importance_any','n_topk_slices'),names(z))) {
      raw <- z[[field]]
      val <- suppressWarnings(as.numeric(raw))
      invalid <- !is.na(raw) & (!is.finite(val) | is.na(val))
      invalid <- invalid | (!is.na(val) & field=='best_rank_any' & val<1) |
        (!is.na(val) & field=='n_topk_slices' &
           (val<0 | abs(val-round(val))>1e-8))
      metric_validity[[length(metric_validity)+1L]] <- data.frame(
        source_file=nm,metric=field,n_invalid=sum(invalid),
        n_missing=sum(is.na(raw)),n_rows=nrow(z),
        status=if(sum(invalid)==0L && any(!is.na(val))) 'PASS' else 'FAIL',
        stringsAsFactors=FALSE)
    }
  }
  metric_validity <- do.call(rbind,metric_validity)
  write_csv(metric_validity,'05a_core_RF_metric_value_checks.csv')
  if (any(metric_validity$status=='FAIL')) {
    add_check('core_RF_metric_values_valid','FAIL','See 05a core metric value checks')
    write_csv(current_checks(),'13_handoff_checks.csv')
    fail('One or more historical RF core metrics contain invalid/non-numeric values.')
  }
  add_check('core_RF_metric_values_valid','PASS',
            'Required historical numeric metrics parse and satisfy basic bounds')
  
  scored <- extract_metrics('rf_candidate_predictors_scored.csv','scored')
  full <- extract_metrics('rf_one_page_synthesis_table_full.csv','onepage')
  top40 <- extract_metrics('rf_one_page_synthesis_table_top40.csv','top40')
  rf_metrics <- data.frame(approved_variable=approved_cleaned,
                           stringsAsFactors=FALSE)
  for (x in list(scored,full,top40)) {
    pos <- match(rf_metrics$approved_variable,x$approved_variable)
    for(nm in setdiff(names(x),'approved_variable'))
      rf_metrics[[nm]] <- x[[nm]][pos]
  }
  conflicts <- list()
  comparable <- c('candidate_score','best_rank_any','max_importance_any',
                  'n_topk_slices','n_framework_groups_topk',
                  'n_contexts_topk','n_outcomes_topk')
  metric_diff <- function(a,b) {
    xa <- suppressWarnings(as.numeric(a)); xb <- suppressWarnings(as.numeric(b))
    both <- !is.na(xa) & !is.na(xb)
    both & abs(xa-xb) > (1e-8 + 1e-6*pmax(abs(xa),abs(xb)))
  }
  for(nm in comparable) {
    a <- paste0('scored_',nm); b <- paste0('onepage_',nm)
    if (!all(c(a,b) %in% names(rf_metrics))) next
    flagged <- metric_diff(rf_metrics[[a]],rf_metrics[[b]])
    if (any(flagged)) conflicts[[length(conflicts)+1L]] <-
        data.frame(approved_variable=rf_metrics$approved_variable[flagged],
                   metric=nm,scored_value=as_txt(rf_metrics[[a]][flagged]),
                   onepage_value=as_txt(rf_metrics[[b]][flagged]),
                   stringsAsFactors=FALSE)
  }
  # Verify the 40-row subset against BOTH all-variable historical sources.
  # A disagreement is retained as a discrepancy rather than overwritten.
  for(nm in comparable) {
    t <- paste0('top40_',nm)
    if (!(t %in% names(rf_metrics))) next
    for(base in c('scored','onepage')) {
      b <- paste0(base,'_',nm)
      if (!(b %in% names(rf_metrics))) next
      flagged <- metric_diff(rf_metrics[[t]],rf_metrics[[b]])
      if(any(flagged)) conflicts[[length(conflicts)+1L]] <- data.frame(
        approved_variable=rf_metrics$approved_variable[flagged],
        metric=paste0(nm,'_top40_vs_',base),
        scored_value=as_txt(rf_metrics[[t]][flagged]),
        onepage_value=as_txt(rf_metrics[[b]][flagged]),
        stringsAsFactors=FALSE)
    }
  }
  metric_conflicts <- if(length(conflicts)) do.call(rbind,conflicts) else
    mkempty(approved_variable=character(),metric=character(),
            scored_value=character(),onepage_value=character())
  write_csv(metric_conflicts,'07_rf_metric_consistency_REVIEW.csv')
  write_csv(rf_metrics,'05_historical_rf_metrics_BY_APPROVED_VARIABLE.csv')
  add_check('historical_rf_metric_conflicts',
            if(nrow(metric_conflicts)) 'REVIEW' else 'PASS',
            paste(nrow(metric_conflicts),'metric discrepancies; original source values retained'))
  
  # ---------------------------------------------------------------------------
  # 6. Source-table membership, detailed RF focus slices, and interactions.
  # ---------------------------------------------------------------------------
  presence <- data.frame(approved_variable=approved_cleaned,
                         stringsAsFactors=FALSE)
  named_sources <- c(
    scored='rf_candidate_predictors_scored.csv',
    onepage_full='rf_one_page_synthesis_table_full.csv',
    onepage_top40='rf_one_page_synthesis_table_top40.csv',
    convergence='rf_convergence_map_topk.csv',
    framework_sensitive='rf_framework_sensitive_topk.csv',
    context_shift='rf_context_shift_topk.csv',
    outcome_all='rf_outcome_specific_candidates_all.csv',
    outcome_top='rf_outcome_specific_candidates_top.csv',
    context_all='rf_context_specific_candidates_all.csv',
    context_top='rf_context_specific_candidates_top.csv',
    framework_all='rf_framework_specific_candidates_all.csv',
    framework_top='rf_framework_specific_candidates_top.csv')
  for (key in names(named_sources)) {
    nm <- named_sources[[key]]
    v <- unique(occurrences$approved_variable[
      occurrences$source_file==nm & !is.na(occurrences$approved_variable)])
    presence[[paste0('in_',key)]] <- approved_cleaned %in% v
  }
  match_source_count <- match(presence$approved_variable,
                              source_presence$approved_variable)
  presence$n_rf_output_tables <- ifelse(is.na(match_source_count),0L,
                                        source_presence$n_rf_output_tables[match_source_count])
  write_csv(presence,'06_rf_source_membership_NOT_RECURRENCE.csv')
  
  interaction_source <- rf_data[['rf_interaction_candidates.csv']]
  if(!is.null(interaction_source) &&
     all(c('A','B') %in% names(interaction_source))) {
    a <- resolve(interaction_source$A)
    b <- resolve(interaction_source$B)
    interaction_audit <- data.frame(
      source_row=seq_len(nrow(interaction_source)),
      interaction_label=if('interaction' %in% names(interaction_source))
        as_txt(interaction_source$interaction) else rep(NA_character_,nrow(interaction_source)),
      raw_A=as_txt(interaction_source$A),
      raw_B=as_txt(interaction_source$B),
      approved_A=a$approved_variable,
      approved_B=b$approved_variable,
      resolution_A=a$resolution_status,
      resolution_B=b$resolution_status,
      stringsAsFactors=FALSE)
    vlev <- stats::setNames(as_txt(cand$measurement_level),approved_cleaned)
    interaction_audit$level_A <- unname(vlev[interaction_audit$approved_A])
    interaction_audit$level_B <- unname(vlev[interaction_audit$approved_B])
    interaction_audit$both_in_approved_inventory <-
      !is.na(interaction_audit$approved_A) &
      !is.na(interaction_audit$approved_B)
    interaction_audit$both_present_in_stage2 <-
      interaction_audit$both_in_approved_inventory &
      interaction_audit$approved_A %in% names(data) &
      interaction_audit$approved_B %in% names(data)
    interaction_audit$pair_nonidentical <-
      interaction_audit$both_in_approved_inventory &
      interaction_audit$approved_A != interaction_audit$approved_B
    interaction_audit$potential_level_structure <- ifelse(
      !interaction_audit$both_in_approved_inventory,'REVIEW_UNRESOLVED_NAMES',
      ifelse(interaction_audit$level_A=='School level' &
               interaction_audit$level_B=='School level','school_by_school',
             ifelse(interaction_audit$level_A=='Student level' &
                      interaction_audit$level_B=='Student level','student_by_student',
                    'student_by_school')))
    interaction_audit$approval_status <-
      'HISTORICAL_RF_CANDIDATE_ONLY_THEORY_REVIEW_REQUIRED'
    ia <- unique(c(interaction_audit$approved_A,
                   interaction_audit$approved_B))
    ia <- ia[!is.na(ia)]
  } else {
    interaction_audit <- mkempty(source_row=integer(),
                                 interaction_label=character(),raw_A=character(),raw_B=character(),
                                 approved_A=character(),approved_B=character(),resolution_A=character(),
                                 resolution_B=character(),level_A=character(),level_B=character(),
                                 both_in_approved_inventory=logical(),both_present_in_stage2=logical(),
                                 pair_nonidentical=logical(),potential_level_structure=character(),
                                 approval_status=character())
    ia <- character(0)
  }
  write_csv(interaction_audit,
            '08_rf_interaction_pairs_HISTORICAL_NOT_APPROVED.csv')
  presence$in_interaction_pair <- presence$approved_variable %in% ia
  # Source member flags are counts of output tables; they must not be mistaken
  # for recurrence measures from independent RF slices. The validated RF
  # recurrence field is n_topk_slices supplied in original scored tables.
  add_check('RF_interaction_pair_audit_created','PASS',
            paste(nrow(interaction_audit),'original interaction-pair rows'))
  
  # ---------------------------------------------------------------------------
  # 6b. Preserve STRATIFIED RF metrics and SMALL-SLICE coverage for Script 04.
  #     These are original RF source rows, not new RF results or regressions.
  # ---------------------------------------------------------------------------
  stratified_files <- c(
    'rf_outcome_specific_candidates_all.csv',
    'rf_outcome_specific_candidates_top.csv',
    'rf_context_specific_candidates_all.csv',
    'rf_context_specific_candidates_top.csv',
    'rf_framework_specific_candidates_all.csv',
    'rf_framework_specific_candidates_top.csv')
  rf_subset_fields <- c('best_rank_subset','max_importance_subset',
                        'n_topk_slices_subset','n_framework_groups_topk_subset',
                        'n_contexts_topk_subset','n_outcomes_topk_subset',
                        'any_top1_subset','any_top3_subset','peak_slice_subset',
                        'subset_score','peak_bonus_subset','breadth_bonus_subset',
                        'importance_bonus_subset')
  strata <- list()
  for(nm in stratified_files) {
    z <- rf_data[[nm]]
    if (is.null(z) || !'variable' %in% names(z)) next
    rr <- resolve(z$variable)
    family <- if(grepl('outcome_specific',nm,fixed=TRUE)) 'outcome' else
      if(grepl('context_specific',nm,fixed=TRUE)) 'context' else 'framework'
    focus_col <- paste0(family,'_focus')
    out <- data.frame(source_file=nm,source_row=seq_len(nrow(z)),
                      rf_source_variable=as_txt(z$variable),
                      approved_variable=rr$approved_variable,
                      resolution_status=rr$resolution_status,
                      evidence_dimension=family,
                      source_scope=if(grepl('_top.csv',nm,fixed=TRUE)) 'TOP' else 'ALL',
                      focus_value=if(focus_col %in% names(z)) as_txt(z[[focus_col]]) else
                        rep(NA_character_,nrow(z)), stringsAsFactors=FALSE)
    for(field in rf_subset_fields) {
      out[[field]] <- if(field %in% names(z)) as_txt(z[[field]]) else
        rep(NA_character_,nrow(z))
    }
    strata[[length(strata)+1L]] <- out
  }
  stratified <- if(length(strata)) do.call(rbind,strata) else
    mkempty(source_file=character(),source_row=integer(),
            rf_source_variable=character(),approved_variable=character(),
            resolution_status=character(),evidence_dimension=character(),
            source_scope=character(),focus_value=character())
  write_csv(stratified,'06b_RF_outcome_context_framework_evidence_LONG.csv')
  add_check('stratified_RF_evidence_preserved','PASS',
            paste(nrow(stratified),'historical outcome/context/framework source rows'))
  
  location <- rf_data[['rf_location_summary_audit_all_slices.csv']]
  if (!is.null(location) && 'variable' %in% names(location)) {
    rr <- resolve(location$variable)
    loc_cols <- setdiff(names(location),'variable')
    loc <- data.frame(rf_source_variable=as_txt(location$variable),
                      approved_variable=rr$approved_variable,
                      resolution_status=rr$resolution_status,
                      location[,loc_cols,drop=FALSE],stringsAsFactors=FALSE,
                      check.names=FALSE)
    # Location summaries are designed as one row per variable; duplicates
    # would make a join ambiguous and must not be silently collapsed.
    mapped_names <- loc$approved_variable[!is.na(loc$approved_variable)]
    location_duplicate_names <- unique(mapped_names[duplicated(mapped_names)])
    add_check('RF_location_summary_unique_approved_variables',
              if(length(location_duplicate_names)) 'REVIEW' else 'PASS',
              paste(length(location_duplicate_names),'duplicate approved names in location summary'))
  } else {
    loc <- mkempty(rf_source_variable=character(),
                   approved_variable=character(),resolution_status=character())
    location_duplicate_names <- character(0)
  }
  write_csv(loc,'06c_RF_slice_coverage_and_small_slice_QUALIFIERS.csv')
  # Join only uniquely keyed location metadata, retaining raw source rows in 06c.
  loc_unique <- loc[!is.na(loc$approved_variable) &
                      !(loc$approved_variable %in% location_duplicate_names),,drop=FALSE]
  add_check('original_RF_location_evidence_preserved','PASS',
            paste(nrow(loc),'location/slice coverage source rows'))
  
  # ---------------------------------------------------------------------------
  # 7. Expose measurement discontinuity and documented candidate-review flags.
  # ---------------------------------------------------------------------------
  corrected <- c('icdv_ict_enquiry_learning_self',
                 'icdv_ict_support_feedback_self','icdv_ict_outside_class_self',
                 'scdv_digital_device_policies_self',
                 'scdv_diversity_multicultural_views_self')
  approved$rf_measurement_provenance <- ifelse(
    approved$cleaned_variable==expected_missing_candidate,
    'ST307 historical RF candidate — Stage 2 measurement hold',
    ifelse(approved$cleaned_variable %in% corrected,
           'Historical RF salience based on prior composite scoring; Stage 2 values corrected — NOT RF-revalidated',
           'No known historic-versus-Stage2 composite discontinuity'))
  approved$rf_history_not_current_effect <-
    'RF predictive screening evidence only; no inferential effect/significance/direction'
  approved$stage2_researcher_review_status <- ifelse(
    approved$cleaned_variable==expected_missing_candidate,
    'HOLD_ST307_MEASUREMENT',
    ifelse(approved$cleaned_variable=='sc_math_marks_above_pass',
           'HOLD_PRIMARY_PENDING_OUTCOME_CONTAMINATION_REVIEW',
           ifelse(approved$cleaned_variable=='sc_minutes_class_period_math',
                  'SC175_EARLY_99998_MISSING_CODE_DOCUMENTED_CHECK_IF_SELECTED',
                  ifelse(approved$cleaned_variable=='icdv_ict_enquiry_learning_self',
                         'IC174_TEN_ITEM_COMPOSITE_WITH_MEASUREMENT_CAVEAT',
                         ifelse(grepl('^st_reason_school_missed_',approved$cleaned_variable),
                                'ST261_CONDITIONAL_ROUTING_REVIEW_IF_SELECTED',
                                'SUBJECT_TO_RESEARCHER_THEORY_MEASUREMENT_AND_CODING_REVIEW')))))
  # Potential stale annotation in current approved inventory; this is a
  # metadata review note ONLY. The approved IC174 score remains ten-item.
  approved$inventory_text_followup <- ifelse(
    approved$cleaned_variable=='icdv_ict_enquiry_learning_self' &
      grepl('nine.of.ten',approved$description,ignore.case=TRUE),
    'Inventory description mentions previously considered nine-item sensitivity option; current decision retains ten-item complete-response score; do not auto-revise',
    '')
  
  handoff <- approved
  for (z in list(rf_metrics,presence)) {
    pp <- match(handoff$cleaned_variable,z$approved_variable)
    for (col in setdiff(names(z),'approved_variable'))
      handoff[[col]] <- z[[col]][pp]
  }
  loc_join_cols <- intersect(c('pisa_locations','mlftau_locations',
                               'global_locations','topk_contexts','topk_frameworks',
                               'topk_n_slices_all','topk_n_slices_eligible','topk_n_slices_small',
                               'any_small_slice_support','min_n_in_slice_topk',
                               'median_n_in_slice_topk'),names(loc_unique))
  pp_loc <- match(handoff$cleaned_variable,loc_unique$approved_variable)
  for (field in loc_join_cols)
    handoff[[paste0('RF_location_',field)]] <- loc_unique[[field]][pp_loc]
  handoff$RF_small_slice_coverage_note <- ifelse(
    !is.na(handoff$cleaned_variable) &
      handoff$cleaned_variable %in% location_duplicate_names,
    'RF location summary has duplicate rows: inspect original source',
    'Historical coverage only; not population representativeness or design-based validation')
  handoff$rf_handoff_in_any_source <- handoff$n_rf_output_tables > 0L |
    handoff$in_interaction_pair
  handoff$rf_handoff_stage <- 'EVIDENCE_TRANSFER_ONLY_NOT_FINAL_MODEL_INCLUSION'
  handoff$final_model_inclusion <- 'UNDECIDED_FOR_SCRIPTS_04_TO_06'
  write_csv(handoff,'09_candidate_RF_handoff_FOR_SCRIPT04_NOT_SELECTED.csv')
  important <- handoff[handoff$stage2_absent_expected_hold |
                         handoff$cleaned_variable %in% c(corrected,
                                                         'sc_minutes_class_period_math','sc_math_marks_above_pass') |
                         handoff$inventory_text_followup!='' |
                         (!is.na(handoff$script02_pct_system_na) &
                            handoff$script02_pct_system_na >= 5),,drop=FALSE]
  write_csv(important,'10_measurement_provenance_and_missingness_REVIEW.csv')
  no_source <- handoff[!handoff$rf_handoff_in_any_source,,drop=FALSE]
  write_csv(no_source,'11_approved_candidates_not_in_loaded_RF_sources_REVIEW.csv')
  add_check('candidate_RF_handoff_preserves_approved_274','PASS',
            paste(nrow(handoff),'inventory entries; no automatic inclusion'))
  add_check('historical_RF_candidate_coverage',
            if(nrow(no_source)) 'REVIEW' else 'PASS',
            paste(nrow(no_source),'approved candidates not found in loaded RF sources'))
  
  # Source summary: raw rows, uniquely mapped approved names and unresolvable
  # old aliases. Raw rows may be repeated by outcome, framework and context.
  coverage <- data.frame(source_file=rf_names,source_role=rf_inventory$source_role,
                         n_source_rows=rf_inventory$n_rows,
                         n_source_variable_rows=integer(length(rf_names)),
                         n_unique_approved_variables=integer(length(rf_names)),
                         n_unmatched_or_alias_rows=integer(length(rf_names)),
                         stringsAsFactors=FALSE)
  for(i in seq_along(rf_names)) {
    x <- occurrences[occurrences$source_file==rf_names[i],,drop=FALSE]
    coverage$n_source_variable_rows[i] <- nrow(x)
    coverage$n_unique_approved_variables[i] <-
      length(unique(x$approved_variable[!is.na(x$approved_variable)]))
    coverage$n_unmatched_or_alias_rows[i] <- sum(is.na(x$approved_variable))
  }
  write_csv(coverage,'12_RF_source_variable_coverage_summary.csv')
  
  # ---------------------------------------------------------------------------
  # 8. Final checks, read-only proof, and status / provenance outputs.
  # ---------------------------------------------------------------------------
  rf_hash_after <- rep(NA_character_,length(rf_paths))
  rf_hash_after[source_exists] <- named_md5(rf_paths[source_exists])
  base_hash_after <- named_md5(unname(source_paths))
  all_sources_unchanged <- identical(unname(source_md5_before),
                                     unname(base_hash_after)) &&
    identical(source_hash_before,rf_hash_after)
  add_check('read_only_all_input_hashes_unchanged',
            if(all_sources_unchanged) 'PASS' else 'FAIL',
            'Accepted dataset/metadata/register and all loaded RF sources unchanged')
  add_check('ST307_held_and_five_corrected_composites_flagged','PASS',
            'RF historical salience preserved without re-estimation')
  add_check('final_regression_specifications_not_generated','PASS',
            'No regression model, effect, sample, significance or imputation estimated')
  full_sources_ready <- n_core_errors==0L && n_supporting_errors==0L
  readiness <- if(!all_sources_unchanged)
    'STOP_SOURCE_INTEGRITY_CHANGE' else if(!full_sources_ready)
      'REVIEW_RF_SUPPORTING_SOURCE_GAPS_BEFORE_SCRIPT04' else if(
        nrow(metric_conflicts)>0L)
        'REVIEW_RF_METRIC_DISCREPANCIES_BEFORE_SCRIPT04' else if(
          nrow(unresolved)>0L)
          'REVIEW_UNMATCHED_RF_SOURCE_NAMES_BEFORE_SCRIPT04' else if(
            length(location_duplicate_names)>0L)
            'REVIEW_RF_LOCATION_DUPLICATES_BEFORE_SCRIPT04' else
              'PROCEED_TO_SCRIPT04_RF_HANDOFF_VERIFIED_WITH_CANDIDATE_REVIEWS'
  write_csv(current_checks(),'13_handoff_checks.csv')
  write_csv(mkempty(stage='Stage 2 Script 03: RF synthesis handoff',
                    readiness_status=readiness,
                    n_expected_rf_sources=length(rf_names),
                    n_rf_sources_loaded=sum(rf_inventory$read_ok),
                    n_core_rf_sources_ok=sum(rf_inventory$read_ok[1:3] &
                                               rf_inventory$required_columns_present[1:3]),
                    n_supporting_source_gaps=n_supporting_errors,
                    n_approved_candidates=nrow(handoff),
                    n_approved_candidates_mentioned_in_loaded_rf_sources=
                      nrow(handoff)-nrow(no_source),
                    n_unmatched_rf_source_rows=nrow(unresolved),
                    n_rf_metric_conflicts=nrow(metric_conflicts),
                    n_stratified_source_rows=nrow(stratified),
                    n_location_summary_rows=nrow(loc),
                    n_location_duplicate_variables=length(location_duplicate_names),
                    expected_held_ST307=expected_missing_candidate,
                    model_specification_status='NOT_CREATED_OR_APPROVED',
                    interpretive_limit='Exploratory predictive salience, not population inference'),
            '14_handoff_readiness_decision.csv')
  manifests <- rbind(
    data.frame(role=names(source_paths),path=unname(source_paths),
               md5_start=unname(source_md5_before),
               md5_end=unname(base_hash_after),stringsAsFactors=FALSE),
    data.frame(role=paste0('RF_source:',rf_names),path=rf_paths,
               md5_start=source_hash_before,md5_end=rf_hash_after,
               stringsAsFactors=FALSE))
  manifests$input_unchanged <- ifelse(is.na(manifests$md5_start),NA,
                                      manifests$md5_start==manifests$md5_end)
  write_csv(manifests,'00_input_and_rf_source_md5_manifest.csv')
  write_csv(mkempty(script03_run_dir=run_dir,
                    verified_script02_run_dir=prior_audit$directory,
                    stage2_rds=data_rds,stage2_rds_md5=source_md5_before[['dataset']],
                    candidate_inventory=candidate_csv,
                    inventory_md5=source_md5_before[['candidate_inventory']],
                    decision_register=decision_register_csv,
                    decision_register_md5=source_md5_before[['decision_register']],
                    original_rf_synthesis_folder=rf_synthesis_dir,
                    readiness_status=readiness),
            '00_run_provenance_summary.csv')
  
  readme <- c(
    'STAGE 2 SCRIPT 03 — RF SYNTHESIS HANDOFF (READ ONLY)',
    paste('Run:',run_dir),
    paste('Matched verified Script 02:',prior_audit$directory),
    paste('Status:',readiness),
    '',
    'Purpose: historical RF evidence handoff ONLY. The approved 274 working',
    'block/context/measurement labels are unchanged. This is not model selection.',
    '03 = source schema; 04 = raw source-by-variable occurrences and aliases;',
    '05 = original scored/one-page RF metrics (not recomputed);',
    '06 = output-table membership, NOT RF cross-model recurrence;',
    '06b = original outcome/context/framework RF subset evidence (long);',
    '06c = original RF location/small-slice coverage qualifiers;',
    '04d = complete scored/full/top40 coverage; 05a = metric value checks;',
    '07 = candidate metric discrepancies to reconcile with original sources;',
    '08 = historical RF interaction pairs (hypotheses, not approved moderation);',
    '09 = 274-row candidate RF evidence for Script 04; no predictor selected;',
    '10 = composite provenance and Stage 2 measurement/missingness cautions;',
    '11 = approved inventory names not found in loaded original RF sources;',
    '12 = source coverage; 13 = checks; 14 = readiness decision.',
    '',
    'RF recurrence (e.g. scored_n_topk_slices), ranks, and importance are',
    'historical source metrics; they are not inferential effect sizes or p values.',
    'Number of RF output files containing a predictor is NOT number of models.',
    'Corrected Stage 2 *_self composite scores were NOT used in the original RF.',
    'Original codes with multiple canonical variants are NOT auto-mapped:',
    'provide an evidence-based crosswalk in a subsequent review if needed.',
    'Historical location coverage and small-slice indicators are not inferential',
    'validation; independent RF validation/stability evidence needs separate',
    'source-based evaluation before it is used for predictor prioritisation.',
    'ST307 remains held. ST261, IC174, SC175 and SC178 need their documented',
    'conditional/coding/measurement/selection treatment when considered.',
    'Never apply raw 95/97/98/99 recoding across all variables.',
    'Script 04 integrates substantive theory, construct and framework mapping.',
    'Script 05 assesses redundancy, coding, sparse categories and collinearity.',
    'Script 06 records researcher-approved outcome-/context-specific models.',
    'Only later does the joint-availability audit assess actual model samples.',
    'All ten plausible values, W_FSTUWT and 80 Fay-BRR weights must be used',
    'appropriately in subsequent design-based survey-weighted inference.',
    '',
    if(n_supporting_errors>0L)
      'WARNING: Some expected supporting RF sources are missing or malformed.'
    else 'All 14 expected RF synthesis sources loaded with expected columns.',
    if(nrow(metric_conflicts)>0L)
      'WARNING: RF metric conflicts require original-source reconciliation.'
    else 'No overlapping RF metric discrepancies detected at declared tolerance.',
    if(nrow(unresolved)>0L)
      'WARNING: unresolved historical RF source variable names need a documented crosswalk.'
    else 'All loaded RF source variable names reconcile to the approved 274.'
  )
  writeLines(readme,file.path(run_dir,'15_INTERPRETATION_README.txt'),
             useBytes=TRUE)
  cat('\nSTAGE 2 SCRIPT 03 RF SYNTHESIS HANDOFF COMPLETE (READ ONLY)\n',
      'Accepted RDS: ',data_rds,'\n',
      'Script 02 linkage: VERIFIED (4 input MD5s + readiness + 72 decisions)\n',
      'Original RF sources loaded: ',sum(rf_inventory$read_ok),'/',length(rf_names),'\n',
      'Approved candidates: ',nrow(cand),'; absent Stage 2: ',
      paste(expected_absent,collapse='; '),'\n',
      'RF historical metric discrepancies: ',nrow(metric_conflicts),'\n',
      'Stratified RF evidence rows: ',nrow(stratified),'\n',
      'Readiness status: ',readiness,'\n',
      'Audit directory: ',run_dir,'\n',sep='')
  if(identical(readiness,'STOP_SOURCE_INTEGRITY_CHANGE'))
    fail('Input file modified during a read-only handoff; check external processes.')
  if(isTRUE(require_all_rf_sources) && n_supporting_errors>0L)
    warning('Handoff completed with documented supporting RF source gaps. ',
            'Review reports 02 and 03; do not advance to Script 04 as full handoff.',
            call.=FALSE)
  if(nrow(metric_conflicts))
    warning('Overlapping RF synthesis metrics disagree: examine 07 CSV before ',
            'relying on these metrics.',call.=FALSE)
  if(nrow(unresolved))
    warning('RF source rows with unresolved variable names: review 04b CSV ',
            'and do not advance to Script 04 without reconciliation.',call.=FALSE)
  invisible(list(output_dir=run_dir,status=readiness,checks=current_checks(),
                 evidence=handoff,source_inventory=rf_inventory,
                 metric_conflicts=metric_conflicts))
}

# Execute when sourced from the project root. Inputs remain READ ONLY.
run_stage2_rf_handoff()
