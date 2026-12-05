# =============================================================================
# SCRIPT 04 — THEORY-LED CANDIDATE CONSTRUCT AND EVIDENCE MATRIX
# Stage 2 / Paper 2 — PISA 2022 Thailand                                      
# Version 1.1 | 12 November 2026 | READ-ONLY INPUTS
# =============================================================================
# PURPOSE
#   Integrate the VERIFIED Script 03 RF handoff (274 historical candidates),
#   canonical PISA / PISA ICT / adapted MLFTAU mapping, the approved seven working
#   blocks, and Script 02 measurement/missingness decisions into a traceable,
#   comprehensive register for subsequent THEORY-LED researcher review.
#
# STAGE BOUNDARY
#   Script 04 CLASSIFIES evidence and offers nonbinding review prompts.
#   Script 05 assesses suitability, measurement redundancy and parsimony.
#   Script 06 fixes researcher-approved model specifications.
#   Script 07 examines model-specific joint availability and missingness.
#   Design-based plausible-value/Fay-BRR models and HLM follow later.
#
# INTERPRETIVE REQUIREMENTS
#   * RF rank, IncNodePurity, recurrence, candidate scores, and top-k coverage
#     reflect EXPLORATORY predictive salience, NOT effect size/direction,
#     statistical significance, adjusted association, or causal influence.
#   * 'Seen in multiple RF output tables' != independent RF replications.
#   * Historical RF values for five corrected _self composites were NOT
#     recalculated on the accepted Stage 2 data. ST307 is held/absent.
#   * Canonical mapping supplies questionnaire/framework labels and broad
#     learning context. Approved working blocks, measurement levels and their
#     existing context labels come from the 274 inventory. They serve different
#     purposes; NO additional context/locus taxonomy is constructed and NO
#     50-variable context-adjudication exercise is required.
#   * Original rank-stability and resampling CSVs supply SOURCE-VERIFIED,
#     candidate-level historical RF evidence in 9 selected model families.
#     This is internal RF stability evidence, not external predictive validation,
#     a population inference, or an independent refit of historical RF models.
#   * Source mapping statements about construct validation, particularly
#     references to superseded Cleaned_24, remain HISTORY, not a newly
#     established claim of current inferential measurement validity.
#   * 'Researcher-approved' original block labels do NOT approve any variable
#     for regression, and provisional role prompts are not model selection.
#   * Skip labels, system NA, eligibility, and measurement holds remain distinct.
#   * No imputation, substantive recoding, model selection, regression,
#     plausible-value pooling or multilevel estimation occurs here.
#   * All inputs are read-only; all outputs go to a unique timestamped folder.
#
# RUN FROM THE PHD PROJECT ROOT
#   source('.../04_theory_led_candidate_construct_evidence_matrix.R')
#   (auto-runs by default; alternatively call run_stage2_script04() explicitly)
# Requirements: base R + bundled utils/tools, no extra packages.
# =============================================================================

run_stage2_script04 <- function(
    data_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2.rds',
    candidate_csv = 'data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    decision_register_csv = 'data/private/metadata/2022/stage2_missingness_decision_register.csv',
    script03_root = 'output/private/inferential_modeling/2022/rf_synthesis_handoff',
    output_root = 'output/private/inferential_modeling/2022/candidate_construct_evidence_matrix',
    rf_validation_root = 'output/private/exploratory_data_analysis/2022/random_forests/rf_validation_outputs',
    rf_resample_root = 'output/private/exploratory_data_analysis/2022/random_forests/reviewer2_resample_size_sensitivity',
    enforce_verified_validation_hashes = TRUE,
    expected_candidates = 274L,
    expected_held = 'stdv_perseverance_agreement_self',
    strict_rf_source_integrity = TRUE
) {
  # ---- General utilities ---------------------------------------------------
  fail <- function(...) stop(paste0(...), call. = FALSE)
  blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  txt <- function(x) { x <- as.character(x); x[is.na(x)] <- ''; trimws(x) }
  na_to_empty <- function(x) { x[is.na(x)] <- ''; x }
  stopif_cols <- function(x, cols, label) {
    missing <- setdiff(cols, names(x))
    if (length(missing)) fail(label, ' missing columns: ', paste(missing, collapse=', '))
    if (anyDuplicated(names(x))) fail(label, ' has duplicate column names.')
  }
  read_csv <- function(path) {
    if (!file.exists(path)) fail('Missing required CSV: ', path)
    ans <- tryCatch(utils::read.csv(path, check.names=FALSE,
                                    stringsAsFactors=FALSE, na.strings=c('', 'NA'),
                                    fileEncoding='UTF-8-BOM'),
                    error=function(e) fail('CSV read failed [', path, ']: ', conditionMessage(e)))
    if (anyDuplicated(names(ans))) fail('Repeated column names: ', path)
    ans
  }
  md5 <- function(path) {
    if (!file.exists(path)) fail('Missing source: ', path)
    z <- unname(tools::md5sum(path))
    if (length(z)!=1L || is.na(z)) fail('Could not checksum: ', path)
    as.character(z)
  }
  num <- function(x, label) {
    y <- suppressWarnings(as.numeric(as.character(x)))
    invalid <- !blank(x) & (is.na(y) | !is.finite(y))
    if (any(invalid)) fail('Invalid numeric value in ',label,': ',
                           paste(head(which(invalid),10L),collapse=', '))
    y
  }
  flag <- function(x) {
    x <- toupper(txt(x))
    x %in% c('TRUE','T','1','YES')
  }
  pack <- function(x) {
    x <- unique(txt(x)); x <- x[nzchar(x)]
    if (length(x)) paste(x,collapse='; ') else ''
  }
  split_tags <- function(x) {
    if (length(x)==0L || blank(x)) return(character())
    z <- trimws(unlist(strsplit(as.character(x),';',fixed=TRUE)))
    z <- z[nzchar(z) & !tolower(z) %in% c('not applicable','n/a','na','none')]
    unique(z)
  }
  write_csv <- function(x, name, dir) {
    utils::write.csv(x,file.path(dir,name),row.names=FALSE,na='',fileEncoding='UTF-8')
  }
  now <- format(Sys.time(),'%Y-%m-%d %H:%M:%S %Z')
  checks <- list()
  add_check <- function(name,status,details) {
    checks[[length(checks)+1L]] <<- data.frame(check=name, status=status,
                                               detail=as.character(details),stringsAsFactors=FALSE)
  }
  
  # ---- 0. Resolve authoritative inputs; no side effects until verified ----
  source_paths <- c(dataset=data_rds, candidate_inventory=candidate_csv,
                    canonical_mapping=mapping_csv,
                    decision_register=decision_register_csv)
  absent <- source_paths[!file.exists(source_paths)]
  if (length(absent)) fail('Missing authoritative input(s):\n  ',
                           paste(absent,collapse='\n  '),
                           '\nRun from the project root. Do not substitute Cleaned_24.')
  start_md5 <- vapply(source_paths,md5,character(1))
  if (!dir.exists(script03_root)) fail('Missing Script 03 audit root: ',script03_root)
  
  required03 <- c('00_run_provenance_summary.csv',
                  '00_input_and_rf_source_md5_manifest.csv',
                  '13_handoff_checks.csv', '14_handoff_readiness_decision.csv',
                  '09_candidate_RF_handoff_FOR_SCRIPT04_NOT_SELECTED.csv',
                  '06b_RF_outcome_context_framework_evidence_LONG.csv',
                  '06c_RF_slice_coverage_and_small_slice_QUALIFIERS.csv',
                  '08_rf_interaction_pairs_HISTORICAL_NOT_APPROVED.csv',
                  '02b_additional_validation_stability_evidence_inventory.csv')
  dirs <- list.dirs(script03_root,recursive=FALSE,full.names=TRUE)
  dirs <- dirs[grepl('^run_',basename(dirs))]
  dirs <- dirs[order(basename(dirs),decreasing=TRUE)]
  linked <- NULL
  for (d in dirs) {
    if (!all(file.exists(file.path(d,required03)))) next
    p <- tryCatch(read_csv(file.path(d,required03[1])),error=function(e) NULL)
    mf <- tryCatch(read_csv(file.path(d,required03[2])),error=function(e) NULL)
    cks <- tryCatch(read_csv(file.path(d,required03[3])),error=function(e) NULL)
    rd <- tryCatch(read_csv(file.path(d,required03[4])),error=function(e) NULL)
    if (is.null(p)||is.null(mf)||is.null(cks)||is.null(rd)) next
    if (nrow(p)!=1L || nrow(rd)!=1L) next
    if (!all(c('role','path','md5_start','md5_end','input_unchanged') %in% names(mf))) next
    if (!all(c('check','status') %in% names(cks))) next
    if (!'readiness_status' %in% names(rd)) next
    if (any(toupper(txt(cks$status))!='PASS')) next
    if (!identical(as.character(rd$readiness_status[1]),
                   'PROCEED_TO_SCRIPT04_RF_HANDOFF_VERIFIED_WITH_CANDIDATE_REVIEWS')) next
    index <- match(names(start_md5),mf$role)
    if (anyNA(index)) next
    if (!identical(unname(as.character(mf$md5_start[index])),
                   unname(as.character(start_md5)))) next
    if (!all(txt(mf$md5_end[index])==unname(start_md5))) next
    if (!all(flag(mf$input_unchanged[index]))) next
    linked <- list(dir=d,provenance=p,manifest=mf,checks=cks,decision=rd)
    break
  }
  if (is.null(linked)) fail('No Script 03 PASS archive matches all four current input hashes.\n',
                            'Rerun Script 03 with the final Stage 2 dataset, inventory, mapping and decision register.')
  
  # Confirm the historical RF source files have not silently changed since 03.
  rf_rows <- grepl('^RF_source:',txt(linked$manifest$role))
  rf_mf <- linked$manifest[rf_rows,,drop=FALSE]
  rf_present <- file.exists(rf_mf$path)
  if (strict_rf_source_integrity && any(!rf_present))
    fail('Historical RF file(s) removed/relocated since Script 03: ',
         paste(rf_mf$path[!rf_present],collapse='; '))
  rf_current_md5 <- rep(NA_character_,nrow(rf_mf))
  if (any(rf_present)) rf_current_md5[rf_present] <- vapply(rf_mf$path[rf_present],md5,character(1))
  rf_match <- rf_present & (rf_current_md5==txt(rf_mf$md5_end))
  rf_match[is.na(rf_match)] <- FALSE
  if (strict_rf_source_integrity && any(!rf_match))
    fail('Original RF source hash mismatch since accepted Script 03: ',
         paste(rf_mf$path[!rf_match],collapse='; '))
  add_check('verified_upstream_script03','PASS',paste(basename(linked$dir),
                                                      '- all Script 03 checks PASS, four input hashes match'))
  add_check('historical_rf_source_integrity',
            if(all(rf_match)) 'PASS' else 'REVIEW',
            paste(sum(rf_match),'/',length(rf_match),'historical RF sources still match'))
  
  # ---- 1. Create versioned outputs; copy no source files -------------------
  dir.create(output_root,recursive=TRUE,showWarnings=FALSE)
  run_id <- paste0('run_',format(Sys.time(),'%Y%m%d_%H%M%S'),
                   '_pid',Sys.getpid())
  out <- file.path(output_root,run_id)
  if (dir.exists(out) || !dir.create(out,showWarnings=FALSE))
    fail('Could not create unique Script 04 output directory: ',out)
  w <- function(x,name) write_csv(x,name,out)
  w(data.frame(role=names(source_paths),path=unname(source_paths),
               md5_start=unname(start_md5),stringsAsFactors=FALSE),
    '00_authoritative_input_manifest_START.csv')
  w(data.frame(script03_run_dir=linked$dir,
               prior_status=as.character(linked$decision$readiness_status[1]),
               script03_checks_passed=sum(toupper(txt(linked$checks$status))=='PASS'),
               dataset_md5=start_md5['dataset'],
               inventory_md5=start_md5['candidate_inventory'],
               canonical_mapping_md5=start_md5['canonical_mapping'],
               decision_register_md5=start_md5['decision_register'],
               verified_at=now,stringsAsFactors=FALSE),
    '01_verified_script03_linkage.csv')
  w(data.frame(role=rf_mf$role,path=rf_mf$path,
               stage03_md5=rf_mf$md5_end,current_md5=rf_current_md5,
               match=rf_match,stringsAsFactors=FALSE),
    '01b_historical_rf_source_integrity.csv')
  
  # ---- 2. Exact canonical mapping (never join by ambiguous original code) --
  inventory <- read_csv(candidate_csv)
  mapping <- read_csv(mapping_csv)
  handoff <- read_csv(file.path(linked$dir,'09_candidate_RF_handoff_FOR_SCRIPT04_NOT_SELECTED.csv'))
  long_rf <- read_csv(file.path(linked$dir,'06b_RF_outcome_context_framework_evidence_LONG.csv'))
  slice_rf <- read_csv(file.path(linked$dir,'06c_RF_slice_coverage_and_small_slice_QUALIFIERS.csv'))
  interactions <- read_csv(file.path(linked$dir,'08_rf_interaction_pairs_HISTORICAL_NOT_APPROVED.csv'))
  validation03 <- read_csv(file.path(linked$dir,'02b_additional_validation_stability_evidence_inventory.csv'))
  stopif_cols(inventory,c('source_mapping_row','original_pisa_code','cleaned_variable',
                          'measurement_level','learning_context','description',
                          'approved_working_primary_block','classification_status'),'274 inventory')
  stopif_cols(mapping,c('original_variable_name','renamed_variable','pisa_domain',
                        'pisa_construct','pisa_ict_school_domain','pisa_ict_school_construct',
                        'pisa_ict_home_domain','pisa_ict_home_construct','pisa_ict_home_subconstruct',
                        'broad_learning_context','mlftau_domain','mlftau_construct',
                        'data_source','conceptual_group','derived_variable',
                        'derived_variable_validation','framework_overlap'),'canonical mapping')
  stopif_cols(handoff,c('cleaned_variable','original_pisa_code','measurement_level',
                        'learning_context','approved_working_primary_block','script02_present_in_stage2',
                        'script02_pct_system_na','script02_n_valid_skip','script02_n_random_skip',
                        'register_primary_model_disposition','stage2_researcher_review_status',
                        'rf_measurement_provenance','scored_n_topk_slices','scored_n_outcomes_topk',
                        'scored_n_framework_groups_topk','scored_n_contexts_topk',
                        'scored_best_rank_any','scored_max_importance_any',
                        'RF_location_any_small_slice_support','rf_handoff_stage'), 'Script 03 candidate handoff')
  stopif_cols(long_rf,c('approved_variable','evidence_dimension','source_scope',
                        'focus_value','n_topk_slices_subset','best_rank_subset',
                        'max_importance_subset','source_file'),'RF stratified evidence')
  stopif_cols(slice_rf,c('approved_variable','any_small_slice_support',
                         'topk_n_slices_small'),'RF slice evidence')
  stopif_cols(interactions,c('approved_A','approved_B','both_present_in_stage2',
                             'potential_level_structure'), 'historical interaction pairs')
  if(nrow(inventory)!=expected_candidates || nrow(handoff)!=expected_candidates)
    fail('Expected exactly ',expected_candidates,' candidates in both inventory and Script 03.')
  if(any(blank(inventory$cleaned_variable)) || anyDuplicated(inventory$cleaned_variable))
    fail('Inventory has missing/duplicate cleaned names.')
  if(any(blank(mapping$renamed_variable)) || anyDuplicated(mapping$renamed_variable))
    fail('Canonical mapping does not have unique renamed_variable keys.')
  if(any(blank(handoff$cleaned_variable)) || anyDuplicated(handoff$cleaned_variable))
    fail('Script 03 handoff names are incomplete/duplicated.')
  if (!setequal(inventory$cleaned_variable,handoff$cleaned_variable))
    fail('Approved 274 candidate set differs from verified Script 03 handoff.')
  names274 <- as.character(inventory$cleaned_variable)
  h <- handoff[match(names274,handoff$cleaned_variable),,drop=FALSE]
  m_idx <- match(names274,mapping$renamed_variable)
  if(anyNA(m_idx)) fail('Unmapped approved names: ',paste(names274[is.na(m_idx)],collapse=', '))
  m <- mapping[m_idx,,drop=FALSE]
  map_row_expected <- m_idx + 1L  # CSV row 1 = header
  audit_join <- data.frame(cleaned_variable=names274,
                           inventory_original_code=inventory$original_pisa_code,
                           mapping_original_code=m$original_variable_name,
                           handoff_original_code=h$original_pisa_code,
                           inventory_mapping_row=inventory$source_mapping_row,
                           canonical_csv_row=map_row_expected,
                           exact_name_match=(names274==as.character(m$renamed_variable)),
                           exact_original_code_match=(txt(inventory$original_pisa_code)==txt(m$original_variable_name) &
                                                        txt(inventory$original_pisa_code)==txt(h$original_pisa_code)),
                           exact_mapping_row_match=(as.character(inventory$source_mapping_row)==as.character(map_row_expected)),
                           exact_handoff_block_match=(txt(inventory$approved_working_primary_block)==txt(h$approved_working_primary_block)),
                           exact_handoff_level_match=(txt(inventory$measurement_level)==txt(h$measurement_level)),
                           exact_handoff_context_match=(txt(inventory$learning_context)==txt(h$learning_context)),
                           stringsAsFactors=FALSE)
  w(audit_join,'02_exact_name_mapping_and_block_integrity.csv')
  match_fields <- grep('^(exact_)',names(audit_join),value=TRUE)
  if(any(!as.matrix(audit_join[,match_fields,drop=FALSE])))
    fail('Approved metadata or source mapping differs from verified Script 03. See 02_exact_name_mapping_and_block_integrity.csv')
  add_check('274_exact_mapping_and_inventory_alignment','PASS',
            'All names, original codes, canonical row numbers, blocks, levels and contexts match')
  
  if(anyDuplicated(long_rf[,c('source_file','approved_variable','evidence_dimension','source_scope','focus_value')]))
    fail('Unexpected duplicate RF stratified evidence keys: inspect Script 03 long evidence.')
  if(any(!(long_rf$approved_variable %in% names274)))
    fail('Unapproved variable in RF stratified evidence.')
  if(anyDuplicated(slice_rf$approved_variable)) fail('Duplicated RF location-summary candidates.')
  add_check('rf_stratified_and_slice_evidence_integrity','PASS',
            paste(nrow(long_rf),'stratified rows;',nrow(slice_rf),'slice-location rows'))
  
  # ---- 3. Source-faithful framework membership; multiple labels retained --
  fields <- list(
    PISA_QUESTIONNAIRE=c(domain='pisa_domain',construct='pisa_construct'),
    PISA_ICT_IN_SCHOOL=c(domain='pisa_ict_school_domain',
                         construct='pisa_ict_school_construct'),
    PISA_ICT_OUT_OF_SCHOOL=c(domain='pisa_ict_home_domain',
                             construct='pisa_ict_home_construct',
                             subconstruct='pisa_ict_home_subconstruct'),
    ADAPTED_MLFTAU=c(domain='mlftau_domain',construct='mlftau_construct'))
  member_rows <- list()
  for (i in seq_along(names274)) {
    for (framework in names(fields)) {
      for (dimension in names(fields[[framework]])) {
        col <- unname(fields[[framework]][dimension])
        x <- split_tags(m[[col]][i])
        if (!length(x)) next
        member_rows[[length(member_rows)+1L]] <- data.frame(
          cleaned_variable=names274[i], original_pisa_code=inventory$original_pisa_code[i],
          framework=framework,dimension=dimension,label=x,
          original_unsplit_value=as.character(m[[col]][i]),
          mapping_column=col,canonical_mapping_row=map_row_expected[i],
          stringsAsFactors=FALSE)
      }
    }
  }
  framework_long <- if(length(member_rows)) do.call(rbind,member_rows) else
    data.frame(cleaned_variable=character(),original_pisa_code=character(),
               framework=character(),dimension=character(),label=character(),
               original_unsplit_value=character(),mapping_column=character(),
               canonical_mapping_row=integer(),stringsAsFactors=FALSE)
  w(framework_long,'03_framework_membership_MULTILABEL_SOURCE_FAITHFUL.csv')
  school_ict <- !vapply(m$pisa_ict_school_domain, function(z) !length(split_tags(z)),logical(1)) |
    !vapply(m$pisa_ict_school_construct,function(z) !length(split_tags(z)),logical(1))
  home_ict <- !vapply(m$pisa_ict_home_domain,function(z) !length(split_tags(z)),logical(1)) |
    !vapply(m$pisa_ict_home_construct,function(z) !length(split_tags(z)),logical(1))
  mlftau <- vapply(m$mlftau_domain,function(z) length(split_tags(z))>0L,logical(1))
  add_check('canonical_framework_membership_preserved','PASS',
            paste(nrow(framework_long),'source-provenance labelled memberships, multi-label retained'))
  
  # ---- 4. Preserve existing contexts, without a competing taxonomy --------
  # The canonical mapping and approved inventory describe different aspects
  # of the variables. Keep both columns unchanged in the matrix; no algorithmic
  # "context disagreement" flag, new locus category or researcher sign-off.
  mapping_context <- txt(m$broad_learning_context)
  inventory_context <- txt(inventory$learning_context)
  add_check('existing_learning_contexts_preserved','PASS',
            'Canonical broad learning context and 274-inventory learning context retained without reclassification')
  
  # ---- 5. Stratified RF evidence with scoped variables and no invented n ----
  long_rf$n_topk_slices_numeric <- num(long_rf$n_topk_slices_subset,
                                       'RF subset top-k slice count')
  long_rf$observed_topk_support <- !is.na(long_rf$n_topk_slices_numeric) &
    long_rf$n_topk_slices_numeric > 0
  long_rf$inventory_learning_context <- inventory_context[
    match(long_rf$approved_variable,names274)]
  long_rf$approved_working_block <- inventory$approved_working_primary_block[
    match(long_rf$approved_variable,names274)]
  long_rf$measurement_level <- inventory$measurement_level[
    match(long_rf$approved_variable,names274)]
  long_rf$record_interpretation <- paste(
    'Historical RF source-supplied TOP-K slice evidence;',
    'not a PISA survey sample count or independent validation.')
  w(long_rf,'05_RF_outcome_context_framework_evidence_LONG_ENRICHED.csv')
  summarize_dim <- function(variable,dimension,scope='ALL') {
    z <- long_rf[long_rf$approved_variable==variable &
                   long_rf$evidence_dimension==dimension &
                   long_rf$source_scope==scope & long_rf$observed_topk_support,,drop=FALSE]
    pack(z$focus_value)
  }
  # Include both top-k evidence (from ALL-source records) and explicit TOP lists.
  outcome_all <- vapply(names274,summarize_dim,character(1),'outcome','ALL')
  outcome_top <- vapply(names274,summarize_dim,character(1),'outcome','TOP')
  context_all <- vapply(names274,summarize_dim,character(1),'context','ALL')
  context_top <- vapply(names274,summarize_dim,character(1),'context','TOP')
  framework_all <- vapply(names274,summarize_dim,character(1),'framework','ALL')
  framework_top <- vapply(names274,summarize_dim,character(1),'framework','TOP')
  rf_stratified_summary <- data.frame(cleaned_variable=names274,
                                      RF_outcome_topk_from_ALL=outcome_all,RF_outcome_from_TOP=outcome_top,
                                      RF_context_topk_from_ALL=context_all,RF_context_from_TOP=context_top,
                                      RF_framework_topk_from_ALL=framework_all,RF_framework_from_TOP=framework_top,
                                      RF_outcome_topk_n_from_ALL=vapply(strsplit(outcome_all,';',fixed=TRUE),
                                                                        function(z) if(length(z)==1L && !nzchar(z)) 0L else length(z),integer(1)),
                                      RF_stratified_evidence_note='RF slice-based historical evidence; not current regression association',
                                      stringsAsFactors=FALSE)
  w(rf_stratified_summary,'05b_rf_stratified_summary_BY_CANDIDATE.csv')
  add_check('stratified_RF_transfer','PASS','Scoped outcome/context/framework labels retained; no effect estimates created')
  
  # ---- 6. Verify original RF stability and resampling evidence -------------
  # These are original historical RF outputs, not scores from Stage 2 v2.
  # We check original source hashes against the independently inspected
  # 12 Nov 2026 source-review manifests, then recalculate key PV recurrence
  # quantities and validate the original 5,000-draw reproduction.
  val_paths <- c(
    pv_importance=file.path(rf_validation_root,'rank_stability',
                            'rf_rank_stability_importance_by_pv.csv'),
    pv_recurrence=file.path(rf_validation_root,'rank_stability',
                            'rf_rank_stability_top_predictor_recurrence.csv'),
    pv_performance=file.path(rf_validation_root,'performance_checks',
                             'rf_validation_performance_by_pv_FULL_270models.csv'),
    resample_wide=file.path(rf_resample_root,
                            '09_all_predictor_rank_audit_wide.csv'),
    resample_reproduction=file.path(rf_resample_root,
                                    '10_original_n5000_reproduction_check.csv'))
  expected_val_md5 <- c(
    pv_importance='1a04fb94f28f597668d124556d52aabb',
    pv_recurrence='6cdea886629ae61a0c38a2515ae89eba',
    pv_performance='a1a10b988ff9222a3e2b4a0396572554',
    resample_wide='e20988aed65918db1a830d67ffea1b71',
    resample_reproduction='30500e621a3786eec120a62b021ba667')
  missing_validation <- val_paths[!file.exists(val_paths)]
  if(length(missing_validation)) fail(
    'Original RF validation input(s) absent:\n  ',
    paste(missing_validation,collapse='\n  '),
    '\nThese are existing project outputs, NOT the derived Script04 review ZIP. ',
    'Check rf_validation_root and rf_resample_root. Do not substitute new RF runs.')
  val_start_md5 <- vapply(val_paths,md5,character(1))
  val_verified_hash <- unname(val_start_md5)==unname(expected_val_md5[names(val_paths)])
  if(enforce_verified_validation_hashes && any(!val_verified_hash)) fail(
    'Validation source bytes differ from the reviewed 12 Nov 2026 originals: ',
    paste(names(val_paths)[!val_verified_hash],collapse=', '),
    '. Investigate source versions before using historical stability findings.')
  add_check('original_validation_source_provenance',
            if(all(val_verified_hash)) 'PASS' else 'REVIEW',
            paste(sum(val_verified_hash),'/',length(val_paths),
                  'RF validation/sensitivity sources match inspected MD5 manifests'))
  rank_pv <- read_csv(val_paths['pv_importance'])
  recur <- read_csv(val_paths['pv_recurrence'])
  perf <- read_csv(val_paths['pv_performance'])
  resample <- read_csv(val_paths['resample_wide'])
  reproduce <- read_csv(val_paths['resample_reproduction'])
  stopif_cols(rank_pv,c('model_family','validation_level','outcome','pv',
                        'variable','rank_in_pv','norm_importance','n_predictors','top5','top10',
                        'top20','top10_is_full_slice','top20_is_full_slice',
                        'n_available_before_sampling','n_sampled'),'Original PV RF importance')
  stopif_cols(recur,c('model_family','validation_level','outcome','variable',
                      'n_pv_models','n_predictors','n_top5','n_top10','n_top20',
                      'mean_rank','sd_rank','mean_norm_importance','max_norm_importance',
                      'top10_is_full_slice','top20_is_full_slice'),'Original PV recurrence')
  stopif_cols(perf,c('model_family','validation_level','outcome','pv',
                     'oob_r2','oob_rmse','n_available_before_sampling','n_sampled'),
              'Original model-level OOB performance')
  stopif_cols(resample,c('outcome','variable','original_saved_n5000_rank',
                         'weighted_n5000_repro_rank','weighted_n3000_rank','weighted_n7525_rank',
                         'full_unweighted_rank','original_saved_n5000_norm_importance',
                         'weighted_n5000_repro_norm_importance'),'Original resample rank audit')
  stopif_cols(reproduce,c('outcome','exact_rank_reproduction',
                          'spearman_all_predictors'),'Original 5,000-draw reproduction')
  key <- function(d,cols) do.call(paste,c(d[cols],sep='||'))
  rank_key_cols <- c('model_family','outcome','variable')
  pv_key_cols <- c(rank_key_cols,'pv')
  if(anyDuplicated(key(rank_pv,pv_key_cols)) ||
     anyDuplicated(key(recur,rank_key_cols)) ||
     anyDuplicated(key(perf,c('model_family','outcome','pv'))) ||
     anyDuplicated(key(resample,c('outcome','variable'))))
    fail('Duplicated identity key in original RF validation or sensitivity source.')
  if(!all(recur$variable %in% names274) ||
     !all(rank_pv$variable %in% names274) ||
     !all(resample$variable %in% names274))
    fail('Original RF validation/sensitivity sources contain unmapped candidate names.')
  if(!setequal(unique(c(recur$variable,resample$variable)),names274))
    fail('Original validation/sensitivity sources do not cover all 274 historical candidates.')
  if(nrow(rank_pv)!=31800L || nrow(recur)!=3180L ||
     nrow(perf)!=270L || nrow(resample)!=822L)
    fail('RF validation source row counts differ from verified source review (31800/3180/270/822).')
  if(any(num(rank_pv$n_available_before_sampling,'historical RF input n')!=7525L) ||
     any(num(rank_pv$n_sampled,'historical RF weighted draws')!=5000L) ||
     any(num(perf$n_available_before_sampling,'historical performance input n')!=7525L) ||
     any(num(perf$n_sampled,'historical performance weighted draws')!=5000L))
    fail('Historical RF validation sample provenance differs from the accepted 7525-case / 5000-draw screen.')
  families <- unique(txt(recur$model_family))
  if(length(families)!=9L ||
     !setequal(unique(txt(recur$outcome)),c('MATH','READ','SCIE')) ||
     length(unique(key(perf,c('model_family','outcome','pv'))))!=270L)
    fail('Unexpected RF model-family, outcome or PV coverage in original validation data.')
  pv_groups <- split(seq_len(nrow(rank_pv)),key(rank_pv,rank_key_cols))
  if(!setequal(names(pv_groups),key(recur,rank_key_cols)))
    fail('PV importance model/outcome/variable keys differ from recurrence summary.')
  # Recalculate top-k counts, mean rank and normalised importance from raw PV
  # records; never confuse within-PV recurrence with across-model RF slices.
  problems <- character()
  record_problem <- function(i,reason) {
    if(length(problems)<15L) problems <<- c(problems,paste(i,reason))
  }
  rk <- num(rank_pv$rank_in_pv,'rank stability PV rank')
  ni <- num(rank_pv$norm_importance,'rank stability PV normalised importance')
  for(i in seq_len(nrow(recur))) {
    ix <- pv_groups[[key(recur[i,,drop=FALSE],rank_key_cols)]]
    if(is.null(ix)) { record_problem(i,'missing PV records'); next }
    if(length(ix)!=10L || length(unique(rank_pv$pv[ix]))!=10L ||
       as.integer(recur$n_pv_models[i])!=10L) {
      record_problem(i,'not ten unique PVs'); next
    }
    for(kk in c('5','10','20')) {
      observed <- sum(flag(rank_pv[[paste0('top',kk)]][ix]))
      reported <- as.integer(recur[[paste0('n_top',kk)]][i])
      if(is.na(reported) || observed!=reported)
        record_problem(i,paste0('top',kk,' count mismatch'))
    }
    if(!is.finite(as.numeric(recur$mean_rank[i])) ||
       abs(mean(rk[ix])-as.numeric(recur$mean_rank[i]))>1e-8 ||
       abs(stats::sd(rk[ix])-as.numeric(recur$sd_rank[i]))>1e-8 ||
       abs(mean(ni[ix])-as.numeric(recur$mean_norm_importance[i]))>1e-8 ||
       abs(max(ni[ix])-as.numeric(recur$max_norm_importance[i]))>1e-8)
      record_problem(i,'PV rank/importance mismatch')
    np <- as.integer(recur$n_predictors[i])
    if(any(as.integer(rank_pv$n_predictors[ix])!=np) ||
       any(flag(rank_pv$top10_is_full_slice[ix])!=(np<=10L)) ||
       any(flag(rank_pv$top20_is_full_slice[ix])!=(np<=20L)) ||
       flag(recur$top10_is_full_slice[i])!=(np<=10L) ||
       flag(recur$top20_is_full_slice[i])!=(np<=20L))
      record_problem(i,'model-size/full-slice mismatch')
  }
  if(length(problems)) fail('Original PV recurrence verification failed: ',
                            paste(problems,collapse='; '))
  add_check('source_PV_recurrence_recalculated','PASS',paste(
    nrow(recur),'candidate/model/outcome cells verified against',nrow(rank_pv),
    'individual PV RF records; top5/top10/top20 and rank/importance parity'))
  
  # Model-level OOB evidence has no candidate attribution.
  perf$oob_r2 <- num(perf$oob_r2,'model-level OOB R2')
  perf$oob_rmse <- num(perf$oob_rmse,'model-level OOB RMSE')
  if(anyNA(perf$oob_r2) || anyNA(perf$oob_rmse) ||
     any(perf$oob_rmse<=0) ||
     !setequal(unique(perf$model_family),families))
    fail('Unexpected missing/invalid model-level RF performance values.')
  perf_model <- aggregate(cbind(oob_r2,oob_rmse)~
                            validation_level+model_family+outcome, data=perf,FUN=mean)
  perf_model$n_model_pv_records <- 10L
  perf_model$interpretation <- paste(
    'HISTORICAL_RF_MODEL_LEVEL_OOB_PERFORMANCE_ONLY;',
    'NOT candidate-specific verification or PISA design-based inference')
  w(perf_model,'06c_RF_OOB_performance_MODEL_LEVEL_ONLY.csv')
  
  # Original resample-size sensitivity: verify each of 274 variables x 3 outcomes
  # and exact saved-versus-reproduced weighted 5000-draw rankings/importance.
  if(!setequal(unique(resample$outcome),c('MATH','READ','SCIE')) ||
     any(table(resample$outcome)!=274L) ||
     !setequal(unique(resample$variable),names274))
    fail('RF resample sensitivity does not contain 274 variables for each outcome.')
  rank_fields <- c('original_saved_n5000_rank','weighted_n5000_repro_rank',
                   'weighted_n3000_rank','weighted_n7525_rank','full_unweighted_rank')
  for(outcome in c('MATH','READ','SCIE')) {
    z <- resample[resample$outcome==outcome,,drop=FALSE]
    for(field in rank_fields) {
      vals <- num(z[[field]],paste('resample',outcome,field))
      if(anyNA(vals) || !setequal(vals,seq_len(274L)))
        fail('Invalid RF resample ranking for ',outcome,' / ',field)
    }
  }
  if(!all(num(resample$original_saved_n5000_rank,'saved rank')==
          num(resample$weighted_n5000_repro_rank,'reproduced rank')) ||
     any(abs(num(resample$original_saved_n5000_norm_importance,
                 'saved importance')-
             num(resample$weighted_n5000_repro_norm_importance,
                 'reproduced importance'))>1e-10) ||
     nrow(reproduce)!=3L ||
     !setequal(reproduce$outcome,c('MATH','READ','SCIE')) ||
     !all(flag(reproduce$exact_rank_reproduction)) ||
     any(abs(num(reproduce$spearman_all_predictors,'reproduction rho')-1)>1e-10))
    fail('Original weighted 5,000-draw resample reproduction does not match.')
  add_check('RF_resample_weighting_sensitivity_verified','PASS',
            '822 outcome/candidate records; original weighted 5000-draw ranks and normalised importance exactly reproduced')
  
  # Preserve originating model and outcome; identify top-k full-slice cases.
  recur$original_pisa_code <- inventory$original_pisa_code[
    match(recur$variable,names274)]
  recur$top10_interpretable <- !flag(recur$top10_is_full_slice)
  recur$top20_interpretable <- !flag(recur$top20_is_full_slice)
  recur$validation_interpretation <- paste(
    'Historical within-model, across-PV RF ranking consistency;',
    'not independent external validation or regression evidence')
  w(recur,'06_candidate_rank_stability_SOURCE_VERIFIED_LONG.csv')
  resample$original_pisa_code <- inventory$original_pisa_code[
    match(resample$variable,names274)]
  resample$source_interpretation <- paste(
    'Historical 7525-case RF sample; compares draw-size and weighting conditions;',
    'not Stage 2 8096-student regression evidence')
  w(resample,'06b_RF_resample_sensitivity_SOURCE_VERIFIED_LONG.csv')
  w(data.frame(role=names(val_paths),source_path=unname(val_paths),
               reviewed_20261112_MD5=unname(expected_val_md5[names(val_paths)]),
               md5_at_start=unname(val_start_md5),
               matches_reviewed_source=val_verified_hash,stringsAsFactors=FALSE),
    '06d_RF_original_validation_source_MD5_START.csv')
  
  # Candidate-level COVERAGE, not an automatic relevance or inclusion score.
  stab_n_models <- integer(length(names274))
  stab_n_families <- integer(length(names274))
  stab_n_outcomes <- integer(length(names274))
  stab_top10_eligible <- integer(length(names274))
  stab_top10_stable80 <- integer(length(names274))
  stab_top20_eligible <- integer(length(names274))
  stab_top20_stable80 <- integer(length(names274))
  resample_baseline_top20_n <- integer(length(names274))
  resample_preserved3000_n <- integer(length(names274))
  resample_preserved7525_n <- integer(length(names274))
  resample_preserved_unweighted_n <- integer(length(names274))
  for (i in seq_along(names274)) {
    z <- recur[recur$variable==names274[i],,drop=FALSE]
    stab_n_models[i] <- nrow(z)
    stab_n_families[i] <- length(unique(z$model_family))
    stab_n_outcomes[i] <- length(unique(z$outcome))
    stab_top10_eligible[i] <- sum(z$top10_interpretable)
    stab_top20_eligible[i] <- sum(z$top20_interpretable)
    stab_top10_stable80[i] <- sum(z$top10_interpretable &
                                    num(z$n_top10,'PV top10 recurrence')>=0.8*num(z$n_pv_models,'PV count'))
    stab_top20_stable80[i] <- sum(z$top20_interpretable &
                                    num(z$n_top20,'PV top20 recurrence')>=0.8*num(z$n_pv_models,'PV count'))
    q <- resample[resample$variable==names274[i],,drop=FALSE]
    base20 <- num(q$original_saved_n5000_rank,'original rank')<=20
    resample_baseline_top20_n[i] <- sum(base20)
    resample_preserved3000_n[i] <- sum(base20 &
                                         num(q$weighted_n3000_rank,'weighted n3000 rank')<=20)
    resample_preserved7525_n[i] <- sum(base20 &
                                         num(q$weighted_n7525_rank,'weighted n7525 rank')<=20)
    resample_preserved_unweighted_n[i] <- sum(base20 &
                                                num(q$full_unweighted_rank,'unweighted rank')<=20)
  }
  val_status <- rep('SOURCE_VERIFIED_HISTORICAL_RF_STABILITY_9_SELECTED_MODEL_FAMILIES',
                    length(names274))
  add_check('candidate_level_RF_stability_coverage','PASS',
            paste('Original RF evidence mapped to',length(names274),
                  'candidates; 9 selected model families, not universal model validation'))
  
  # ---- 7. Candidate-level conceptual role PROMPTS (not actual choices) -----
  block_num <- sub('^RF-informed Block ([0-9]+):.*','\\1',
                   txt(inventory$approved_working_primary_block))
  if(any(!(block_num %in% as.character(1:7))))
    fail('Unexpected approved working block outside B1-B7.')
  roles <- c(
    '1'='POTENTIAL_SOCIOECONOMIC_OR_HOME_RESOURCE_ADJUSTMENT',
    '2'='POTENTIAL_ICT_ACCESS_OR_RESOURCE_CONDITION',
    '3'='POTENTIAL_ICT_USE_OR_DIGITAL_LEARNING_PRACTICE',
    '4'='POTENTIAL_ICT_ATTITUDE_OR_SELF_EFFICACY',
    '5'='POTENTIAL_LEARNER_DISPOSITION_OR_WELLBEING_ADJUSTMENT',
    '6'='POTENTIAL_INSTRUCTIONAL_CONDITION_OR_CLASSROOM_CONTEXT',
    '7'='POTENTIAL_SCHOOL_CAPACITY_OR_INSTITUTIONAL_CONTEXT')
  role_prompt <- unname(roles[block_num])
  role_scope <- ifelse(inventory$measurement_level=='School level',
                       'SCHOOL_LEVEL_MEASUREMENT; CONSIDER_CONTEXTUAL_HLM_ROLE',
                       'STUDENT_LEVEL_MEASUREMENT; CONSIDER_DESIGN_BASED_ROLE')
  role_prompt[names274==expected_held] <- 'HOLD_UNAVAILABLE_ST307_MEASUREMENT'
  role_prompt[names274=='sc_math_marks_above_pass'] <-
    'HOLD_POTENTIAL_OUTCOME_CONTAMINATION'
  blocked <- names274 %in% c(expected_held,'sc_math_marks_above_pass')
  if(sum(names274==expected_held)!=1L)
    fail('Expected a single held ST307 entry.')
  if(flag(h$script02_present_in_stage2[match(expected_held,names274)]))
    fail('Held ST307 unexpectedly present in Stage 2; investigate before continuing.')
  
  # ---- 8. Preserve historical moderation hypotheses, without approval ------
  # Source construct labels are already available in the framework membership
  # output. Statistical redundancy/alternative-operationalisation review
  # belongs to Script 05, not a 274-row generic shared-label flag.
  w(interactions,'08_historical_interaction_pairs_ORIGINAL.csv')
  interactions$A_context_from_approved_inventory <- inventory_context[
    match(interactions$approved_A,names274)]
  interactions$B_context_from_approved_inventory <- inventory_context[
    match(interactions$approved_B,names274)]
  interactions$A_working_block <- inventory$approved_working_primary_block[
    match(interactions$approved_A,names274)]
  interactions$B_working_block <- inventory$approved_working_primary_block[
    match(interactions$approved_B,names274)]
  interactions$script04_interpretation <- 'HISTORICAL_MODERATION_IDEA_NOT_APPROVED'
  w(interactions,'08b_interaction_pairs_THEORY_LEVEL_REVIEW.csv')
  in_pair <- names274 %in% unique(c(interactions$approved_A,interactions$approved_B))
  
  # ---- 9. Main 274-variable matrix; authoritative source fields retained ---
  core <- data.frame(
    source_mapping_row=inventory$source_mapping_row,
    original_pisa_code=inventory$original_pisa_code,
    cleaned_variable=names274,
    source_dataset=m$data_source,
    mapping_conceptual_group=m$conceptual_group,
    description=inventory$description,
    measurement_level=inventory$measurement_level,
    inventory_learning_context=inventory_context,
    mapping_broad_learning_context=mapping_context,
    approved_working_primary_block=inventory$approved_working_primary_block,
    inventory_classification_status=inventory$classification_status,
    pisa_questionnaire_domain=m$pisa_domain,
    pisa_questionnaire_construct=m$pisa_construct,
    pisa_ict_in_school_domain=m$pisa_ict_school_domain,
    pisa_ict_in_school_construct=m$pisa_ict_school_construct,
    pisa_ict_out_of_school_domain=m$pisa_ict_home_domain,
    pisa_ict_out_of_school_construct=m$pisa_ict_home_construct,
    pisa_ict_out_of_school_subconstruct=m$pisa_ict_home_subconstruct,
    mlftau_domain=m$mlftau_domain,
    mlftau_construct=m$mlftau_construct,
    mapping_framework_overlap_original=m$framework_overlap,
    mapped_to_in_school_ict_framework=school_ict,
    mapped_to_out_of_school_ict_framework=home_ict,
    mapped_to_adapted_mlftau=mlftau,
    mapping_derived_variable_field=m$derived_variable,
    mapping_derived_validation_HISTORICAL=m$derived_variable_validation,
    mapping_derived_calculation_HISTORICAL=m$derived_variable_calculation,
    mapping_skip_logic_HISTORICAL=m$skip_logic,
    mapping_implication_of_skip_HISTORICAL=m$implication_of_skip,
    mapping_missing_value_handling_HISTORICAL_NOT_APPLIED=m$missing_value_handling,
    mapping_raw_data_type_HISTORICAL=m$raw_data_type,
    mapping_cleaned_data_type_HISTORICAL=m$cleaned_data_type,
    historical_rf_scored_candidate_score=num(h$scored_candidate_score,'scored candidate score'),
    historical_rf_best_rank_any=num(h$scored_best_rank_any,'scored best rank'),
    historical_rf_max_normalized_importance_any=num(h$scored_max_importance_any,'scored max importance'),
    historical_rf_n_topk_slices=num(h$scored_n_topk_slices,'scored n topk slices'),
    historical_rf_n_outcomes_topk=num(h$scored_n_outcomes_topk,'scored n outcomes topk'),
    historical_rf_n_framework_groups_topk=num(h$scored_n_framework_groups_topk,'scored n framework groups'),
    historical_rf_n_contexts_topk=num(h$scored_n_contexts_topk,'scored n contexts'),
    historical_rf_global_in_presence=flag(h$scored_appears_global_in),
    historical_rf_global_out_presence=flag(h$scored_appears_global_out),
    historical_rf_global_all_presence=flag(h$scored_appears_global_all),
    historical_rf_in_onepage_top40=flag(h$in_onepage_top40),
    historical_rf_in_convergence_map=flag(h$in_convergence),
    historical_rf_in_framework_sensitive=flag(h$in_framework_sensitive),
    historical_rf_in_context_shift=flag(h$in_context_shift),
    historical_rf_n_output_tables_NOT_RECURRENCES=num(h$n_rf_output_tables,'RF source-table count'),
    historical_rf_onepage_mechanism_profile=h$onepage_mechanism_profile,
    historical_rf_onepage_pisa_profile=h$onepage_pisa_profile,
    historical_rf_onepage_pisa_ict_in_profile=h$onepage_pisa_ict_in_profile,
    historical_rf_onepage_pisa_ict_out_profile=h$onepage_pisa_ict_out_profile,
    historical_rf_onepage_mlftau_profile=h$onepage_mlftau_profile,
    RF_outcome_topk_from_ALL=outcome_all,
    RF_outcome_from_TOP=outcome_top,
    RF_context_topk_from_ALL=context_all,
    RF_context_from_TOP=context_top,
    RF_framework_topk_from_ALL=framework_all,
    RF_framework_from_TOP=framework_top,
    RF_small_slice_support_QUALIFIER=flag(h$RF_location_any_small_slice_support),
    RF_location_n_slices_all=h$RF_location_topk_n_slices_all,
    RF_location_n_slices_eligible=h$RF_location_topk_n_slices_eligible,
    RF_small_slice_n_from_location=h$RF_location_topk_n_slices_small,
    RF_location_min_n_in_slice_topk=h$RF_location_min_n_in_slice_topk,
    RF_location_median_n_in_slice_topk=h$RF_location_median_n_in_slice_topk,
    rf_historical_measurement_provenance=h$rf_measurement_provenance,
    script02_present_in_stage2=flag(h$script02_present_in_stage2),
    script02_variable_class=h$script02_variable_class,
    script02_pct_system_na=num(h$script02_pct_system_na,'system missing percent'),
    script02_pct_strict_unavailable=num(h$script02_pct_strict_unavailable,'strict unavailability'),
    script02_n_valid_skip=num(h$script02_n_valid_skip,'valid skips'),
    script02_n_random_skip=num(h$script02_n_random_skip,'random skips'),
    script02_n_other_labelled_nonresponse=h$script02_n_other_labelled_nonresponse,
    script02_weighted_pct_strict_available=h$script02_weighted_pct_strict_available,
    register_researcher_decision=h$register_researcher_decision,
    register_researcher_rationale=h$register_researcher_rationale,
    register_primary_model_disposition=h$register_primary_model_disposition,
    register_researcher_approval=h$register_researcher_approval,
    register_required_follow_up=h$register_required_follow_up,
    script03_measurement_review_status=h$stage2_researcher_review_status,
    RF_stability_evidence_status=val_status,
    RF_stability_model_outcome_cells=stab_n_models,
    RF_stability_model_families_tested=stab_n_families,
    RF_stability_outcomes_covered=stab_n_outcomes,
    RF_stability_top10_eligible_model_outcome_cells=stab_top10_eligible,
    RF_stability_top10_stable_80pct_PVs_cells=stab_top10_stable80,
    RF_stability_top20_eligible_model_outcome_cells=stab_top20_eligible,
    RF_stability_top20_stable_80pct_PVs_cells=stab_top20_stable80,
    RF_resample_original_top20_outcomes=resample_baseline_top20_n,
    RF_resample_baseline_top20_retained_weighted_n3000=resample_preserved3000_n,
    RF_resample_baseline_top20_retained_weighted_n7525=resample_preserved7525_n,
    RF_resample_baseline_top20_retained_unweighted=resample_preserved_unweighted_n,
    historical_interaction_pair_candidate=in_pair,
    provisional_role_PROMPT_ONLY=role_prompt,
    provisional_level_prompt=role_scope,
    final_regression_inclusion='NOT_DECIDED',
    final_moderation_inclusion='NOT_DECIDED',
    stringsAsFactors=FALSE)
  if (!all(names274==core$cleaned_variable)) fail('Matrix ordering changed.')
  corrected <- c('icdv_ict_enquiry_learning_self',
                 'icdv_ict_support_feedback_self',
                 'icdv_ict_outside_class_self',
                 'scdv_digital_device_policies_self',
                 'scdv_diversity_multicultural_views_self')
  if (!all(corrected %in% names274)) fail('Missing corrected Stage 2 composite.')
  caveats <- character(length(names274))
  for (i in seq_along(names274)) {
    z <- character()
    if(names274[i]==expected_held) z <- c(z,'HOLD_ST307_UNAVAILABLE_UNVALIDATED')
    if(names274[i] %in% corrected) z <- c(z,'CORRECTED_STAGE2_COMPOSITE_HISTORICAL_RF_ONLY')
    if(names274[i]=='sc_minutes_class_period_math') z <- c(z,'SC175_99998_CODE_TRACE_IF_SELECTED')
    if(names274[i]=='sc_math_marks_above_pass') z <- c(z,'SC178_POSSIBLE_OUTCOME_CONTAMINATION_HOLD')
    if(names274[i]=='icdv_ict_enquiry_learning_self') z <- c(z,'IC174_TEN_ITEM_MEASUREMENT_CAVEAT')
    if(grepl('^st_reason_school_missed_',names274[i])) z <- c(z,'ST261_CONDITIONAL_ROUTING_IF_SELECTED')
    if(!is.na(core$script02_pct_system_na[i])) {
      if(core$script02_pct_system_na[i]>=20) z <- c(z,'SYSTEM_NA_AT_LEAST_20_PERCENT')
      else if(core$script02_pct_system_na[i]>=5) z <- c(z,'SYSTEM_NA_AT_LEAST_5_PERCENT')
    }
    if(!is.na(core$script02_n_valid_skip[i]) && core$script02_n_valid_skip[i]>0)
      z <- c(z,'VALID_SKIP_REQUIRES_ELIGIBILITY_REVIEW')
    if(!is.na(core$script02_n_random_skip[i]) && core$script02_n_random_skip[i]>0)
      z <- c(z,'RANDOM_SKIP_PLANNED_NONADMINISTRATION_REVIEW')
    if(core$RF_small_slice_support_QUALIFIER[i]) z <- c(z,'HISTORICAL_RF_SMALL_SLICE_SUPPORT')
    if(in_pair[i]) z <- c(z,'HISTORICAL_MODERATION_HYPOTHESIS_NOT_APPROVED')
    caveats[i] <- pack(z)
  }
  core$review_flags_NOT_EXCLUSION <- caveats
  core$source_record_reference <- paste0(basename(mapping_csv),'::row ',map_row_expected)
  core$historical_RF_reference <- file.path(linked$dir,
                                            '09_candidate_RF_handoff_FOR_SCRIPT04_NOT_SELECTED.csv')
  w(core,'09_THEORY_LED_CANDIDATE_CONSTRUCT_EVIDENCE_MATRIX_274_NOT_SELECTED.csv')
  add_check('matrix_274_complete','PASS',
            paste(nrow(core),'rows,',ncol(core),'columns; no model inclusion approved'))
  
  # ---- 10. Actionable blank researcher register; do not pre-approve roles ---
  researcher <- data.frame(
    cleaned_variable=names274,original_pisa_code=inventory$original_pisa_code,
    approved_working_block=inventory$approved_working_primary_block,
    inventory_learning_context=inventory_context,
    provisional_role_prompt=role_prompt,
    priority_follow_up_flags=caveats,
    construct_reviewer_decision='',
    candidate_role_reviewer_decision='',
    measurement_suitability_reviewer_decision='',
    theoretical_rationale='',
    preferred_operationalisation='',
    possible_moderation_hypothesis='',
    reviewer='',review_date='',
    final_script04_status='EVIDENCE_ASSEMBLED_DECISIONS_DEFERRED_TO_SCRIPT05',
    stringsAsFactors=FALSE)
  w(researcher,'10_RESEARCHER_REVIEW_REGISTER_274_DEFERRED_TO_SCRIPT05.csv')
  w(core[names274 %in% c(expected_held,corrected,
                         'sc_minutes_class_period_math','sc_math_marks_above_pass',
                         'icdv_ict_enquiry_learning_self') |
           grepl('^st_reason_school_missed_',names274) |
           (!is.na(core$script02_pct_system_na)&core$script02_pct_system_na>=5),,
         drop=FALSE],
    '11_PRIORITY_MEASUREMENT_AND_MISSINGNESS_QUALIFICATIONS.csv')
  
  # ---- 11. Concise conceptual / role summaries; NO selection score --------
  block_summary <- aggregate(rep(1L,nrow(core)),
                             by=list(working_block=core$approved_working_primary_block,
                                     measurement_level=core$measurement_level),FUN=sum)
  names(block_summary)[3] <- 'n_candidates'
  block_summary <- block_summary[order(block_summary$working_block,
                                       block_summary$measurement_level),,drop=FALSE]
  w(block_summary,'12_block_by_measurement_level_summary.csv')
  context_summary <- aggregate(rep(1L,nrow(core)),
                               by=list(context=core$inventory_learning_context),FUN=sum)
  names(context_summary)[2] <- 'n_candidates'
  w(context_summary,'12b_approved_learning_context_summary.csv')
  framework_summary <- aggregate(rep(1L,nrow(framework_long)),
                                 by=list(framework=framework_long$framework,
                                         dimension=framework_long$dimension),FUN=sum)
  names(framework_summary)[3] <- 'n_membership_labels_NOT_n_variables'
  w(framework_summary,'12c_source_framework_membership_summary.csv')
  role_summary <- aggregate(rep(1L,nrow(core)),
                            by=list(role_prompt=core$provisional_role_PROMPT_ONLY),FUN=sum)
  names(role_summary)[2] <- 'n_candidates'
  w(role_summary,'12d_provisional_role_prompt_counts_NOT_SELECTED.csv')
  w(data.frame(
    issue=c('Mapped historical candidates',
            'RF small-slice support qualifiers',
            'PV RF rank stability records independently checked',
            'Historical RF resample-outcome-candidate rows verified',
            'Candidates represented in selected stability models',
            'Held ST307 candidate',
            'Historical moderation pairs',
            'Final regression predictors approved'),
    count=c(length(names274),sum(core$RF_small_slice_support_QUALIFIER),
            nrow(recur),nrow(resample),sum(stab_n_models>0L),
            sum(names274==expected_held),nrow(interactions),0L),
    interpretation=c('Canonical mapping + approved working blocks retained',
                     'Historical RF slice coverage caveat',
                     'Nine selected RF families; ten plausible values, three outcomes',
                     'Comparisons of RF resample size and weighting; 7525 historical RF cases',
                     'Internal rank stability, not external validation or inferential testing',
                     'Historical evidence retained; unavailable from Stage 2 modelling data',
                     'Hypotheses only; none approved for modelling',
                     'Final predictor selection belongs to Scripts 05-06'),
    stringsAsFactors=FALSE),
    '13_key_evidence_and_review_counts.csv')
  
  # ---- 12. Final read-only checksum and handoff decision -------------------
  end_md5 <- vapply(source_paths,md5,character(1))
  unchanged <- unname(start_md5)==unname(end_md5)
  w(data.frame(role=names(source_paths),path=unname(source_paths),
               md5_at_start=unname(start_md5),md5_at_end=unname(end_md5),
               input_unchanged=unchanged,stringsAsFactors=FALSE),
    '14_authoritative_inputs_read_only_FINAL.csv')
  if(any(!unchanged)) fail('Authoritative input file changed during Script 04.')
  val_end_md5 <- vapply(val_paths,md5,character(1))
  val_unchanged <- unname(val_start_md5)==unname(val_end_md5)
  w(data.frame(role=names(val_paths),path=unname(val_paths),
               md5_at_start=unname(val_start_md5),md5_at_end=unname(val_end_md5),
               input_unchanged=val_unchanged,stringsAsFactors=FALSE),
    '14b_RF_validation_inputs_read_only_FINAL.csv')
  if(any(!val_unchanged)) fail('An original RF validation source changed during Script 04.')
  add_check('read_only_authoritative_inputs','PASS',
            'Four authoritative inputs and five original RF validation inputs unchanged')
  add_check('expected_measurement_holds','PASS',paste(
    'ST307 hold, five corrected composites, SC175, SC178 and ST261 caveats carried forward'))
  add_check('no_regression_or_hlm_selection','PASS',
            'All 274 final regression and moderation inclusion entries are NOT_DECIDED')
  check_df <- do.call(rbind,checks)
  w(check_df,'15_script04_audit_checks.csv')
  if(any(check_df$status %in% c('FAIL','BLOCK'))) fail('Blocking Script 04 check.')
  readiness <- data.frame(
    stage='Stage 2 Script 04: theory-led candidate construct and evidence matrix',
    readiness_status='PROCEED_TO_SCRIPT05_CONSTRUCT_EVIDENCE_MATRIX_VERIFIED_WITH_RESEARCHER_REVIEWS',
    approved_candidates=length(names274),
    accepted_script03=linked$dir,
    exact_mapping_matches=sum(audit_join$exact_name_match),
    source_framework_membership_rows=nrow(framework_long),
    rf_stratified_evidence_rows=nrow(long_rf),
    rf_small_slice_qualified_candidates=sum(core$RF_small_slice_support_QUALIFIER),
    verified_original_validation_sources=sum(val_verified_hash),
    rf_stability_model_outcome_candidate_rows=nrow(recur),
    rf_resample_outcome_candidate_rows=nrow(resample),
    historical_interaction_pairs=nrow(interactions),
    final_regression_predictors_approved=0L,
    final_hlm_predictors_approved=0L,
    candidate_researcher_review_status='PENDING_SCRIPT05_SUITABILITY_REDUNDANCY_AND_ROLE_DECISIONS',
    note=paste('Provisional roles and historical RF evidence are not inferential findings;',
               'historical source-verified rank stability is not external validation or population inference'),
    stringsAsFactors=FALSE)
  w(readiness,'16_script04_readiness_decision.csv')
  readme <- c(
    'SCRIPT 04 v1.1 — INTERPRETATION AND REPRODUCIBILITY',
    '===================================================',
    paste('Run:',run_id),paste('Accepted Script 03:',linked$dir),
    'All authoritative inputs, original RF sources and validation CSVs were read-only.',
    '09_THEORY_LED...CSV retains all 274 historical candidates; zero model approvals.',
    '03_framework_membership...CSV retains original multi-label PISA/ICT/MLFTAU membership.',
    'The canonical mapping broad learning context and inventory learning context remain',
    'distinct source columns; no new locus taxonomy or 50-case review is imposed.',
    '05_RF...LONG retains historical outcome/context/framework variation.',
    '06_candidate_rank_stability...LONG retains nine SELECTED RF families and 10 PVs;',
    'its top10/top20 full-slice indicators guard against automatic recurrence.',
    '06b_RF_resample_sensitivity...LONG retains historical weighted/unweighted comparisons.',
    '06c_RF_OOB_performance... is MODEL LEVEL ONLY; do not assign OOB R2 to candidates.',
    '06d... and 14b... document original source hashes and unchanged inputs.',
    'Original PV records independently reproduce source top-k recurrence, mean ranks',
    'and normalised importance. Historical RF models themselves were NOT refitted.',
    'The sensitivity comparison pertains to the prior RF 7525-case sample, not',
    'the current 8096-student Stage 2 regression dataset.',
    'Stability evidence is limited to nine selected model families; absence of testing',
    'in other RF families is not evidence of instability or statistical irrelevance.',
    '07... is intentionally absent; statistical redundancy belongs to Script 05.',
    '08b_interaction_pairs... are historical hypotheses; none approved.',
    '10_RESEARCHER_REVIEW_REGISTER... is a future workflow template, not a demand',
    'to approve every variable individually at the Script 04 stage.',
    'ST307 is held; five corrected Stage 2 composites retain RF historical scores only.',
    'SC175 code, SC178 outcome contamination, ST261 routing and IC174 measurement',
    'remain targeted caveats. Skip labels are not equivalent to item nonresponse.',
    'Script 05: theory-led suitability and redundancy; Script 06: model specifications;',
    'Script 07: joint availability and model-specific missingness sensitivity.',
    'No regression, causal inference, PV pooling or HLM performed in Script 04.')
  writeLines(readme,file.path(out,'17_README_INTERPRETATION.txt'),useBytes=TRUE)
  cat('\nSTAGE 2 SCRIPT 04 THEORY-LED CANDIDATE EVIDENCE MATRIX COMPLETE (READ ONLY)\n',
      'Accepted Script 03: ',linked$dir,'\n',
      'Approved historical candidates: ',length(names274),'\n',
      'Exact canonical mapping: ',sum(audit_join$exact_name_match),'/',length(names274),'\n',
      'Framework membership label rows: ',nrow(framework_long),'\n',
      'RF stratified evidence rows: ',nrow(long_rf),'\n',
      'RF small-slice qualifier candidates: ',sum(core$RF_small_slice_support_QUALIFIER),'\n',
      'Source-verified RF candidate stability records: ',nrow(recur),'\n',
      'Verified resample sensitivity rows: ',nrow(resample),'\n',
      'Historically proposed interactions: ',nrow(interactions),'\n',
      'Final regression candidates selected: 0 (intentional)\n',
      'Readiness: ',readiness$readiness_status,'\n',
      'Output folder: ',out,'\n',sep='')
  invisible(list(output_dir=out,readiness=readiness,matrix=core,checks=check_df))
}

# RStudio Source runs this by default. Change to FALSE only when importing
# the function into another script; for nonstandard paths, call manually.
RUN_SCRIPT04_AUTOMATICALLY <- TRUE
if (isTRUE(RUN_SCRIPT04_AUTOMATICALLY)) run_stage2_script04()
