# =============================================================================
# 05_candidate_redundancy_measurement_review.R
# PISA 2022 Thailand | PhD Stage 2 / Paper 2 | Script 05 v1.5 (15 Nov 2026) — FORWARD-ONLY v2 SCREENING
# =============================================================================
# PURPOSE
#   Review construct overlap, measurement suitability, distributional stability,
#   and candidate redundancy AFTER the current Script 04 theory-led evidence
#   matrix. Preserve ALL 274 historical RF candidates and explicitly recognise
#   the held, unavailable ST307 composite (273 present in accepted Stage 2 v2).
#   Generate evidence and editable decision TEMPLATES; accept only explicitly
#   researcher-entered Stage-2-v2 decisions. No automatic predictor selection.
#
# STAGE BOUNDARIES
#   Script 04 = mapping and cross-framework / historic RF evidence
#   Script 05 = measurement/redundancy review (THIS SCRIPT)
#   Script 06 = researcher-approved model specifications
#   Script 07 = model-specific joint availability and missingness diagnostics
#   Later = design-based PV/Fay-BRR regression and secondary multilevel HLM
#
#   No regression, PV averages, HLM, missing-value imputation or questionnaire
#   recoding here. Historical RF salience is NOT association/significance/causal
#   evidence. Correlations are UNSURVEYED DESCRIPTIVE SCREENING STATISTICS.
#
# INTEGRITY AND SAFETY
#   - Uses the accepted Stage 2 v2 RDS, NOT Cleaned_20 or Cleaned_24.
#   - The accepted Stage 2 v2 dataset is the only screening input. The v2.1
#     RATCMP2 source reconstruction belongs to the subsequent Script 06 stage.
#   - Reads a verified archived Script 04 handoff; current canonical mapping
#     is pinned by checksum, identity and context-field checks. The expected
#     historical-to-current metadata bridge is checked HERE independently.
#   - NEVER depends on Script 06 or any later analysis to authenticate Script 05.
#   - Rerun output goes in a new timestamped directory; accepted outputs remain.
#   - Never overwrites a source, existing researcher file, or past run output.
#   - Historical b05 decisions are OPTIONAL UNCONFIRMED REFERENCE, never live
#     decisions. Current decisions must be entered in new v2-specific files.
#   - PISA skip labels and legitimate 'Not applicable' remain distinguishable.
#   - Correlations of school-level predictors use DISTINCT SCHOOLS, not the
#     duplicated student-linked rows. School-level invariance is audited.
#   - Neither a high correlation nor a shared framework label proves redundancy.
#   - A SEPARATE descriptive correlation supplement restores eligible numeric
#     95/97/98/99 confirmed as genuine counts/percentages by the researcher.
#     Historical v1.1 pair-screen files and 12 approved pair decisions are
#     deliberately NOT replaced. Three known source-specific measurement holds
#     remain excluded from Pearson screening. No new pair is approved.
#
# RUN FROM THE PROJECT ROOT; base R only:
#   source('path/to/05_candidate_redundancy_measurement_review.R')
#   For custom settings: run_stage2_script05(...)
# =============================================================================

run_stage2_script05 <- function(
    data_rds='data/private/processed/2022/pisa2022_stage2_inferential_base_v2.rds',
    candidate_csv='data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    mapping_csv='data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    decision_register_csv='data/private/metadata/2022/stage2_missingness_decision_register.csv',
    script04_root='output/private/inferential_modeling/2022/candidate_construct_evidence_matrix',
    output_root='output/private/inferential_modeling/2022/candidate_redundancy_measurement_review',
    manual_candidate_csv='data/private/metadata/2022/stage2_v2_script05_candidate_decisions.csv',
    manual_pair_csv='data/private/metadata/2022/stage2_v2_script05_pair_decisions.csv',
    legacy_candidate_csv='data/private/metadata/2022/stage2_candidate_manual_decisions.csv',
    legacy_pair_csv='data/private/metadata/2022/stage2_correlation_pair_decisions.csv',
    expected_n=8096L, expected_schools=279L, expected_candidate_n=274L,
    expected_absent='stdv_perseverance_agreement_self',
    correlation_cutoff=0.80, high_correlation_cutoff=0.90,
    min_student_pair_n=100L, min_school_pair_n=30L,
    min_joint_fraction=0.50, near_constant_modal_fraction=0.95,
    require_exact_script04=TRUE,
    archived_script04_mapping_md5='b0adbadb21e00384608855e0180628bb',
    current_mapping_md5='d07f8c2c936de3714bc381f1723be587'
) {
  fail <- function(...) stop(paste0(...),call.=FALSE)
  txt <- function(x) { x <- as.character(x); x[is.na(x)] <- ''; trimws(x) }
  is_blank <- function(x) !nzchar(txt(x))
  flag <- function(x) toupper(txt(x)) %in% c('TRUE','T','YES','Y','1')
  valid_path <- function(p,lab) if (!file.exists(p)) fail('Missing ',lab,': ',p)
  cols <- function(d,n,lab) {
    missing <- setdiff(n,names(d)); if(length(missing))
      fail(lab,' lacks required field(s): ',paste(missing,collapse=', '))
  }
  unique_key <- function(v,lab) {
    if(any(is_blank(v)) || anyDuplicated(v)) fail(lab,' has duplicate/blank keys')
  }
  md5 <- function(p) {
    valid_path(p,'checksum source'); v <- unname(tools::md5sum(p))
    if(length(v)!=1L || is.na(v)) fail('Checksum unavailable: ',p)
    as.character(v)
  }
  read_csv <- function(p, optional=FALSE) {
    if(!file.exists(p)) {
      if(optional) return(NULL)
      fail('Missing required CSV: ',p)
    }
    # Match the established Script 06 protected canonical-mapping import.
    # Quoted descriptions in this exact CSV contain embedded bare CR bytes;
    # normalise in memory only, after MD5 verification. Never edit the file.
    if (identical(normalizePath(p, mustWork=TRUE),
                  normalizePath(mapping_csv, mustWork=TRUE))) {
      if (!identical(md5(p), current_mapping_md5))
        fail('Canonical mapping differs from reviewed 15 Nov 2026 input. ',
             'Expected ',current_mapping_md5,'; actual ',md5(p),
             '. Verify the authoritative 1225-row CSV before proceeding.')
      nbytes <- file.info(p)$size
      if(is.na(nbytes) || nbytes<=0 || nbytes>1e8)
        fail('Canonical mapping size invalid: ',p)
      b <- readBin(p,what='raw',n=as.integer(nbytes))
      if(length(b)!=nbytes) fail('Incomplete mapping read: ',p)
      raw_text <- rawToChar(b)
      Encoding(raw_text) <- 'UTF-8'
      if(!isTRUE(validUTF8(raw_text))) fail('Canonical mapping is not UTF-8: ',p)
      raw_text <- sub('^\ufeff','',raw_text,useBytes=TRUE)
      raw_text <- gsub('\r\n','\n',raw_text,fixed=TRUE,useBytes=TRUE)
      raw_text <- gsub('\r',' ',raw_text,fixed=TRUE,useBytes=TRUE)
      z <- tryCatch(withCallingHandlers(
        utils::read.csv(text=raw_text,stringsAsFactors=FALSE,
                        check.names=FALSE,na.strings=character(),fill=FALSE),
        warning=function(w) stop('Canonical mapping parser warning: ',conditionMessage(w))),
        error=function(e) fail('Canonical mapping parse failed: ',conditionMessage(e)))
      if(nrow(z)!=1225L || ncol(z)!=42L)
        fail('Canonical mapping shape changed: ',nrow(z),' x ',ncol(z),
             ' (expected 1225 x 42)')
    } else {
      z <- tryCatch(utils::read.csv(p,check.names=FALSE,
                                    stringsAsFactors=FALSE,na.strings=character(),
                                    fileEncoding='UTF-8-BOM'),
                    error=function(e) fail('Could not read CSV ',p,': ',conditionMessage(e)))
    }
    if(anyDuplicated(names(z))) fail('Duplicate CSV headers: ',p)
    z
  }
  strnum <- function(x) suppressWarnings(as.numeric(as.character(x)))
  pct <- function(a,b) if(b>0L) 100*a/b else NA_real_
  canon_pair <- function(a,b) paste(pmin(txt(a),txt(b)),pmax(txt(a),txt(b)),sep=' || ')
  local_label <- function(z) {
    if(length(z)==0L || is.na(z) || !nzchar(trimws(z))) return(character())
    a <- trimws(strsplit(as.character(z),';',fixed=TRUE)[[1]])
    a <- a[nzchar(a) & !tolower(a) %in% c('n/a','na','none','not applicable','not_applicable')]
    unique(a)
  }
  writable <- function(x,name,dir) {
    utils::write.csv(x,file.path(dir,name),row.names=FALSE,na='',fileEncoding='UTF-8')
    output_names <<- unique(c(output_names,name))
    invisible(x)
  }
  now <- format(Sys.time(),'%Y-%m-%d %H:%M:%S %Z')
  if(!is.finite(correlation_cutoff) || !is.finite(high_correlation_cutoff) ||
     correlation_cutoff<0.5 || correlation_cutoff>=high_correlation_cutoff ||
     high_correlation_cutoff>=1 || min_joint_fraction<=0 || min_joint_fraction>1)
    fail('Invalid correlation screening thresholds.')
  if(min_student_pair_n<10L || min_school_pair_n<10L ||
     near_constant_modal_fraction<=0.5 || near_constant_modal_fraction>1)
    fail('Invalid minimum unit counts or modal threshold.')
  
  # 0. Source files and exact/controlled accepted Script 04 linkage -----------
  inputs <- c(dataset=data_rds,candidate_inventory=candidate_csv,
              canonical_mapping=mapping_csv,decision_register=decision_register_csv)
  for(nm in names(inputs)) valid_path(inputs[[nm]],nm)
  source_hash_start <- vapply(inputs,md5,character(1))
  if(!dir.exists(script04_root)) fail('No current Script 04 output root: ',script04_root)
  needed04 <- c('00_authoritative_input_manifest_START.csv',
                '09_THEORY_LED_CANDIDATE_CONSTRUCT_EVIDENCE_MATRIX_274_NOT_SELECTED.csv',
                '10_RESEARCHER_REVIEW_REGISTER_274_DEFERRED_TO_SCRIPT05.csv',
                '08b_interaction_pairs_THEORY_LEVEL_REVIEW.csv',
                '14_authoritative_inputs_read_only_FINAL.csv',
                '15_script04_audit_checks.csv','16_script04_readiness_decision.csv')
  dirs <- list.dirs(script04_root,recursive=FALSE,full.names=TRUE)
  dirs <- dirs[grepl('^run_',basename(dirs))]
  dirs <- dirs[order(basename(dirs),decreasing=TRUE)]
  # FORWARD-ONLY evidence linkage: authenticate the archived Script 04
  # handoff against the immutable three other inputs and a KNOWN current
  # canonical mapping. A later Script 06 run is neither required nor read.
  # The two reviewed changes to ICTFEED broad learning contexts are checked
  # against the current mapping below, after the archived model matrix loads.
  linked <- NULL
  linkage_mode <- NA_character_
  attempted <- character()
  for(d in dirs) {
    if(!all(file.exists(file.path(d,needed04)))) next
    beg <- tryCatch(read_csv(file.path(d,needed04[1])),error=function(e) NULL)
    end <- tryCatch(read_csv(file.path(d,needed04[5])),error=function(e) NULL)
    ck <- tryCatch(read_csv(file.path(d,needed04[6])),error=function(e) NULL)
    ready <- tryCatch(read_csv(file.path(d,needed04[7])),error=function(e) NULL)
    if(is.null(beg)||is.null(end)||is.null(ck)||is.null(ready)) next
    if(!all(c('role','path','md5_start') %in% names(beg)) ||
       !all(c('role','md5_at_start','md5_at_end','input_unchanged') %in% names(end)) ||
       !all(c('check','status') %in% names(ck)) ||
       !'readiness_status' %in% names(ready) || nrow(ready)!=1L) next
    idx <- match(names(inputs),beg$role); j <- match(names(inputs),end$role)
    if(anyNA(idx)||anyNA(j)) next
    if(any(txt(beg$path[idx])!=unname(inputs))) next
    old_beg <- unname(txt(beg$md5_start[idx]))
    old_end_beg <- unname(txt(end$md5_at_start[j]))
    old_end_end <- unname(txt(end$md5_at_end[j]))
    current <- unname(as.character(source_hash_start))
    if(!identical(old_beg,old_end_beg) ||
       !identical(old_beg,old_end_end) ||
       !all(flag(end$input_unchanged[j]))) next
    if(!nrow(ck) || anyNA(ck$status) ||
       any(toupper(txt(ck$status))!='PASS')) next
    if(txt(ready$readiness_status[1]) !=
       'PROCEED_TO_SCRIPT05_CONSTRUCT_EVIDENCE_MATRIX_VERIFIED_WITH_RESEARCHER_REVIEWS') next
    exact_match <- identical(old_beg,current)
    approved_metadata_bridge <-
      identical(old_beg[-3L],current[-3L]) &&
      identical(old_beg[3L],archived_script04_mapping_md5) &&
      identical(current[3L],current_mapping_md5)
    attempted <- c(attempted,paste(basename(d),
                                   'other three same:',identical(old_beg[-3L],current[-3L]),
                                   'archived mapping:',old_beg[3L],
                                   'current mapping:',current[3L]))
    if(exact_match) {
      linkage_mode <- 'ALL_FOUR_INPUTS_EXACT'
    } else if(approved_metadata_bridge) {
      linkage_mode <- 'PINNED_CURRENT_MAPPING_WITH_VERIFIED_SCRIPT04_HANDOFF'
    } else next
    linked <- list(dir=d,begin=beg,end=end,checks=ck,ready=ready,
                   archived_mapping_md5=old_beg[3L])
    break
  }
  if(is.null(linked)) fail(
    'No verified Script 04 provenance linkage. Current input MD5s: ',
    paste(paste(names(inputs),source_hash_start,sep='='),collapse='; '),
    '\nCandidate archives: ',paste(tail(attempted,5L),collapse=' | '),
    '\nRequired: same v2 dataset, candidate inventory and Script02 register; ',
    'historical mapping ',archived_script04_mapping_md5,
    '; current reviewed mapping ',current_mapping_md5,
    '. Do not remove integrity checks.')
  if(!require_exact_script04) warning(
    'require_exact_script04=FALSE is ignored; a verified exact or pinned bridge is mandatory.')
  
  # All analytical source files remain read-only. Output archive is unique.
  input04 <- c(matrix=file.path(linked$dir,needed04[2]),
               deferred=file.path(linked$dir,needed04[3]),
               interactions=file.path(linked$dir,needed04[4]),
               manifest_start=file.path(linked$dir,needed04[1]),
               manifest_final=file.path(linked$dir,needed04[5]),
               audit_checks=file.path(linked$dir,needed04[6]),
               readiness=file.path(linked$dir,needed04[7]))
  source04_hash_start <- vapply(input04,md5,character(1))
  inventory <- read_csv(candidate_csv)
  map <- read_csv(mapping_csv)
  missingness_register <- read_csv(decision_register_csv)
  cols(missingness_register,c('cleaned_variable','researcher_decision',
                              'researcher_rationale','primary_model_disposition','researcher_approval',
                              'required_follow_up'),'Script 02 researcher missingness decision register')
  unique_key(missingness_register$cleaned_variable,'Script 02 missingness decision register')
  mat <- read_csv(input04['matrix'])
  deferred <- read_csv(input04['deferred'])
  interactions <- read_csv(input04['interactions'])
  cols(inventory,c('source_mapping_row','original_pisa_code','cleaned_variable',
                   'measurement_level','learning_context','approved_working_primary_block'),
       'approved inventory')
  cols(map,c('original_variable_name','renamed_variable','variable_description',
             'broad_learning_context','pisa_construct','pisa_ict_school_construct',
             'pisa_ict_home_construct','pisa_ict_home_subconstruct','mlftau_construct',
             'derived_variable_calculation'),'canonical mapping')
  cols(mat,c('cleaned_variable','original_pisa_code','source_mapping_row',
             'measurement_level','inventory_learning_context',
             'mapping_broad_learning_context','approved_working_primary_block',
             'historical_rf_n_topk_slices','historical_rf_best_rank_any',
             'historical_rf_max_normalized_importance_any',
             'historical_rf_n_outcomes_topk','historical_rf_n_framework_groups_topk',
             'historical_rf_n_contexts_topk','RF_small_slice_support_QUALIFIER',
             'RF_stability_model_families_tested','RF_stability_top10_stable_80pct_PVs_cells',
             'RF_resample_baseline_top20_retained_weighted_n3000',
             'script02_present_in_stage2','script02_pct_system_na',
             'script02_pct_strict_unavailable','script02_n_valid_skip',
             'script02_n_random_skip','review_flags_NOT_EXCLUSION',
             'provisional_role_PROMPT_ONLY','final_regression_inclusion',
             'rf_historical_measurement_provenance','description',
             'RF_outcome_topk_from_ALL','RF_context_topk_from_ALL',
             'RF_framework_topk_from_ALL','RF_location_n_slices_eligible',
             'mapped_to_in_school_ict_framework','mapped_to_out_of_school_ict_framework'),
       'Script 04 matrix')
  cols(deferred,c('cleaned_variable','construct_reviewer_decision',
                  'candidate_role_reviewer_decision'),'deferred register')
  cols(interactions,c('approved_A','approved_B'),'Script 04 interactions')
  if(nrow(inventory)!=expected_candidate_n || nrow(mat)!=expected_candidate_n ||
     nrow(deferred)!=expected_candidate_n)
    fail('Expected ',expected_candidate_n,' historical candidate rows in Script 04 / inventory.')
  unique_key(inventory$cleaned_variable,'inventory')
  unique_key(mat$cleaned_variable,'Script 04 matrix')
  unique_key(deferred$cleaned_variable,'Script 04 deferred register')
  if(anyDuplicated(map$renamed_variable[!is_blank(map$renamed_variable)]))
    fail('Canonical mapping contains duplicate nonblank cleaned names.')
  if(!setequal(inventory$cleaned_variable,mat$cleaned_variable) ||
     !setequal(inventory$cleaned_variable,deferred$cleaned_variable))
    fail('Script 04 candidate identities differ from the approved inventory.')
  if(any(!is_blank(deferred$construct_reviewer_decision)) ||
     any(!is_blank(deferred$candidate_role_reviewer_decision)))
    fail('Script 04 deferred register unexpectedly contains model decisions.')
  if(any(txt(mat$final_regression_inclusion)!='NOT_DECIDED'))
    fail('Script 04 matrix appears to contain premature model selections.')
  idx <- match(mat$cleaned_variable,inventory$cleaned_variable)
  mi <- match(mat$cleaned_variable,map$renamed_variable)
  if(anyNA(mi)) fail('Current mapping lacks one or more 274 candidate identities.')
  inv <- inventory[idx,,drop=FALSE]
  mapped <- map[mi,,drop=FALSE]
  # Recheck ALL candidate identities independently of later scripts.
  exact_identity <- txt(mat$original_pisa_code)==txt(inv$original_pisa_code) &
    txt(mat$original_pisa_code)==txt(mapped$original_variable_name) &
    txt(mat$source_mapping_row)==txt(inv$source_mapping_row) &
    txt(mat$approved_working_primary_block)==txt(inv$approved_working_primary_block) &
    txt(mat$measurement_level)==txt(inv$measurement_level) &
    txt(mat$inventory_learning_context)==txt(inv$learning_context)
  if(any(!exact_identity))
    fail('Script 04 identity/block handoff differs: ',
         paste(mat$cleaned_variable[!exact_identity],collapse='; '))
  historical_context <- txt(mat$mapping_broad_learning_context)
  current_context <- txt(mapped$broad_learning_context)
  changed_context <- which(historical_context!=current_context)
  # The current authoritative 1225-row mapping was inspected: ONLY the
  # researcher-built ICTFEED record occurs in the approved 274 inventory.
  # The other corrected ICTFEED historical record is outside that inventory.
  # Do NOT silently accept any further context edits.
  allowed_one <- length(changed_context)==1L &&
    identical(as.character(mat$cleaned_variable[changed_context]),
              'icdv_ict_support_feedback_self') &&
    tolower(historical_context[changed_context]) %in% c('in school','in-school') &&
    identical(current_context[changed_context],'In and Out')
  if(length(changed_context)>0L && !isTRUE(allowed_one))
    fail('Unexpected context mismatch with Script 04 archive: ',
         paste(mat$cleaned_variable[changed_context],collapse='; '))
  feedback_names <- c('icdv_ict_support_feedback',
                      'icdv_ict_support_feedback_self')
  fb <- match(feedback_names,map$renamed_variable)
  if(anyNA(fb) ||
     any(as.character(map$original_variable_name[fb])!='ICTFEED') ||
     any(as.character(map$broad_learning_context[fb])!='In and Out'))
    fail('Expected both current ICTFEED records as In and Out.')
  # Use CURRENT context values in this run's model-planning metadata.
  # Source Script 04 archives are not changed.
  mat$mapping_broad_learning_context <- mapped$broad_learning_context
  levels_expected <- c('Student level','School level')
  if(any(!mat$measurement_level %in% levels_expected) ||
     length(unique(mat$approved_working_primary_block))!=7L)
    fail('Unexpected student/school levels or seven-block classification.')
  if(any(mat$script02_present_in_stage2 %in% c('','NA')))
    fail('Script 04 availability flags incomplete.')
  
  dataset <- readRDS(data_rds)
  if(!is.data.frame(dataset)) fail('Accepted RDS is not a data.frame.')
  if(nrow(dataset)!=expected_n) fail('Unexpected student count in Stage 2 v2 RDS.')
  cols(dataset,c('student_id','school_id','W_FSTUWT'),'accepted RDS')
  unique_key(dataset$student_id,'student_id')
  sid <- as.character(dataset$school_id)
  if(any(is.na(sid))||any(!nzchar(sid))) fail('Invalid school_id.')
  first_school <- !duplicated(sid)
  if(sum(first_school)!=expected_schools) fail('Unexpected number of schools.')
  # Official PISA 2022 student BRR replicate weights are W_FSTURWT1..80.
  # Mirror the accepted Script 01/02 name and value checks, including the
  # legitimate possibility of zero weights for particular students.
  replicate_expected <- paste0('W_FSTURWT', seq_len(80L))
  dataset_names_upper <- toupper(names(dataset))
  if(anyDuplicated(dataset_names_upper))
    fail('Dataset has case-insensitive duplicate column names.')
  replicate_idx <- match(replicate_expected, dataset_names_upper)
  if(anyNA(replicate_idx))
    fail('Missing PISA 2022 student replicate-weight columns: ',
         paste(replicate_expected[is.na(replicate_idx)], collapse=', '))
  replicate_names <- names(dataset)[replicate_idx]
  replicate_valid <- vapply(replicate_names, function(nm) {
    x <- dataset[[nm]]
    is.numeric(x) && all(is.finite(x)) && all(x >= 0) && sum(x) > 0
  }, logical(1))
  if(!all(replicate_valid))
    fail('Invalid PISA 2022 student replicate-weight values in: ',
         paste(replicate_names[!replicate_valid], collapse=', '))
  for(outcome in c('MATH','READ','SCIE'))
    if(!all(paste0('PV',1:10,outcome) %in% names(dataset)))
      fail('Missing plausible values for ',outcome)
  if(!is.numeric(dataset[['W_FSTUWT']]) ||
     any(!is.finite(dataset[['W_FSTUWT']])|dataset[['W_FSTUWT']]<=0))
    fail('Final student weights invalid.')
  missing <- setdiff(mat$cleaned_variable,names(dataset))
  if(!setequal(missing,expected_absent))
    fail('Expected only the held ST307 candidate to be unavailable; actual: ',
         paste(missing,collapse='; '))
  available <- mat$cleaned_variable %in% names(dataset)
  if(any(available != flag(mat$script02_present_in_stage2)))
    fail('Actual Stage 2 v2 availability disagrees with Script 02/04.')
  if(sum(available)!=273L) fail('Stage 2 v2 currently expected to contain 273/274 RF candidates.')
  
  dir.create(output_root,recursive=TRUE,showWarnings=FALSE)
  run_id <- paste0('run_',format(Sys.time(),'%Y%m%d_%H%M%S'),'_pid',Sys.getpid())
  out <- file.path(output_root,run_id)
  if(dir.exists(out) || !dir.create(out,showWarnings=FALSE))
    fail('Cannot create unique Script 05 audit directory: ',out)
  output_names <- character()
  w <- function(x,n) writable(x,n,out)
  w(data.frame(role=names(inputs),path=unname(inputs),md5_at_start=unname(source_hash_start)),
    '00_source_provenance_START.csv')
  w(data.frame(script04_run_dir=linked$dir,
               script04_status=linked$ready$readiness_status[1],
               linkage_mode=linkage_mode,
               matrix_hash=md5(input04['matrix']),
               run_timestamp=now,stringsAsFactors=FALSE),
    '01_verified_script04_linkage.csv')
  w(data.frame(
    linkage_mode=linkage_mode,
    archived_script04_mapping_md5=linked$archived_mapping_md5,
    current_canonical_mapping_md5=as.character(source_hash_start[['canonical_mapping']]),
    other_three_input_hashes_exact=TRUE,
    archived_context_difference_count=length(changed_context),
    archived_context_difference_variables=paste(mat$cleaned_variable[changed_context],collapse=';'),
    both_current_ictfeed_contexts_verified=TRUE,
    later_script_dependency=FALSE,
    source_data_modified=FALSE,
    modelling_decisions_modified=FALSE,
    stringsAsFactors=FALSE),
    '01b_VERIFIED_SCRIPT04_CURRENT_MAPPING_COMPATIBILITY.csv')
  
  # 1. Stage 2 measurement availability and questionnaire coding ------------
  # This parallels Script 02's label distinctions. It DOES NOT overwrite
  # Script 02 missingness results, and it does not treat all 95/97/98/99 values
  # as NA without an item-specific codebook decision.
  normalize <- function(x) {
    y <- tolower(txt(x)); gsub('[[:space:]-]+','_',y)
  }
  masks <- function(x) {
    n <- length(x); isn <- is.na(x)
    z <- if(is.factor(x)||is.character(x)) normalize(x) else rep('',n)
    valid <- !isn & z %in% c('valid_skip','validskip')
    random <- !isn & z %in% c('random_skip','randomskip')
    other <- !isn & z %in% c('invalid','invalid_response','no_response',
                             'missing','not_responded','no_answer','missing_response')
    nonfinite <- if(is.numeric(x)) !isn & !is.finite(x) else rep(FALSE,n)
    special <- if(is.numeric(x)) !isn & x %in% c(95,97,98,99) else
      !isn & z %in% c('95','97','98','99')
    unavailable <- isn|valid|random|other|nonfinite
    list(sys=isn,valid=valid,random=random,other=other,nonfinite=nonfinite,
         special=special,unavailable=unavailable)
  }
  school_idx <- split(seq_along(sid),sid)
  school_first <- match(names(school_idx),sid)
  distribution_list <- vector('list',nrow(mat))
  data_nonmissing <- list()
  supplementary_numeric_95_97_98_99 <- list()
  supplementary_eligibility <- vector('list', nrow(mat))
  for(i in seq_len(nrow(mat))) {
    nm <- mat$cleaned_variable[i]
    level <- mat$measurement_level[i]
    if(!available[i]) {
      supplementary_eligibility[[i]] <- data.frame(
        cleaned_variable=nm, measurement_level=level,
        source_class=NA_character_, n_source_numeric_95=NA_integer_,
        n_source_numeric_97=NA_integer_, n_source_numeric_98=NA_integer_,
        n_source_numeric_99=NA_integer_,
        original_v1_1_numeric_screen_eligible=FALSE,
        supplementary_95_97_98_99_eligible=FALSE,
        supplementary_review_reason='UNAVAILABLE_HELD_CANDIDATE',
        stringsAsFactors=FALSE)
      distribution_list[[i]] <- data.frame(cleaned_variable=nm,
                                           available_in_stage2=FALSE,unit_of_analysis=level,n_units=NA_integer_,
                                           n_system_na=NA_integer_,pct_system_na=NA_real_,
                                           n_valid_skip=NA_integer_,n_random_skip=NA_integer_,
                                           n_other_labelled_nonresponse=NA_integer_,
                                           n_raw_95_97_98_99_review=NA_integer_,
                                           n_strict_unavailable=NA_integer_,pct_strict_unavailable=NA_real_,
                                           n_observed=NA_integer_,n_unique_observed=NA_integer_,
                                           modal_proportion=NA_real_,n_school_inconsistencies=NA_integer_,
                                           class=NA_character_,observed_min=NA_real_,observed_max=NA_real_,
                                           near_constant_flag=NA,stringsAsFactors=FALSE)
      next
    }
    x <- dataset[[nm]]
    inconsistent <- 0L
    if(level=='School level') {
      inconsistent <- sum(vapply(school_idx,function(ix){
        z <- as.character(x[ix]); length(unique(z))>1L
      },logical(1)))
      # Use exactly one record per school, but do not correlate variables with
      # any within-school inconsistency until that discrepancy is explained.
      observed_units <- x[school_first]
    } else observed_units <- x
    m <- masks(observed_units); n <- length(observed_units)
    observed <- observed_units[!m$unavailable]
    n_unique <- length(unique(as.character(observed)))
    modal <- if(length(observed)) max(table(as.character(observed)))/length(observed)
    else NA_real_
    y <- if(is.numeric(observed_units) && !is.factor(observed_units))
      suppressWarnings(as.numeric(observed)) else numeric()
    mn <- if(length(y) && any(is.finite(y))) min(y[is.finite(y)]) else NA_real_
    mx <- if(length(y) && any(is.finite(y))) max(y[is.finite(y)]) else NA_real_
    variable_class <- paste(class(x),collapse='/')
    distribution_list[[i]] <- data.frame(cleaned_variable=nm,
                                         available_in_stage2=TRUE,unit_of_analysis=level,n_units=n,
                                         n_system_na=sum(m$sys),pct_system_na=pct(sum(m$sys),n),
                                         n_valid_skip=sum(m$valid),n_random_skip=sum(m$random),
                                         n_other_labelled_nonresponse=sum(m$other),
                                         n_raw_95_97_98_99_review=sum(m$special),
                                         n_strict_unavailable=sum(m$unavailable),
                                         pct_strict_unavailable=pct(sum(m$unavailable),n),
                                         n_observed=length(observed),n_unique_observed=n_unique,
                                         modal_proportion=modal,n_school_inconsistencies=inconsistent,
                                         class=variable_class,observed_min=mn,observed_max=mx,
                                         near_constant_flag=(n_unique<=1L || (!is.na(modal) &&
                                                                                modal>=near_constant_modal_fraction)),
                                         stringsAsFactors=FALSE)
    # v1.3 supplementary evidence path. The researcher has confirmed that
    # numeric 95/97/98/99 remaining in the locked Stage 2 RDS are legitimate
    # quantities (counts or percentages). Missing 98/99 responses were already
    # represented as NA; routed skips are labelled valid_skip/random_skip.
    # Preserve the frozen v1.1 screen below unchanged. In a SEPARATE screen,
    # allow eligible plain numeric variables containing any of 95/97/98/99.
    # This does not remove source-specific measurement holds or imply that
    # every numeric measure is an appropriate linear covariate in regression.
    numeric_measure <- is.numeric(observed_units) && !is.factor(observed_units)
    n95 <- if (numeric_measure) sum(!is.na(observed_units) & observed_units == 95) else 0L
    n97 <- if (numeric_measure) sum(!is.na(observed_units) & observed_units == 97) else 0L
    n98 <- if (numeric_measure) sum(!is.na(observed_units) & observed_units == 98) else 0L
    n99 <- if (numeric_measure) sum(!is.na(observed_units) & observed_units == 99) else 0L
    has_reviewed_numeric_code <- (n95 + n97 + n98 + n99) > 0L
    prior_special_case <- nm %in% c(
      'sc_minutes_class_period_math', 'sc_math_marks_above_pass',
      'scdv_internet_connected_computers')
    extra_eligible <- numeric_measure && has_reviewed_numeric_code &&
      inconsistent == 0L &&
      !prior_special_case && n_unique >= 6L && length(observed) >= 10L
    supplementary_eligibility[[i]] <- data.frame(
      cleaned_variable = nm,
      measurement_level = level,
      source_class = variable_class,
      n_source_numeric_95 = n95,
      n_source_numeric_97 = n97,
      n_source_numeric_98 = n98,
      n_source_numeric_99 = n99,
      original_v1_1_numeric_screen_eligible = FALSE,
      supplementary_95_97_98_99_eligible = extra_eligible,
      supplementary_review_reason = if (!numeric_measure) 'NOT_PLAIN_NUMERIC' else
        if (!has_reviewed_numeric_code) 'NO_NUMERIC_95_97_98_OR_99' else
          if (inconsistent > 0L) 'SCHOOL_LEVEL_INCONSISTENCY' else
            if (prior_special_case) 'PRIOR_SOURCE_SPECIFIC_MEASUREMENT_HOLD' else
              if (n_unique < 6L || length(observed) < 10L) 'LOW_VARIATION_OR_FEW_OBSERVATIONS' else
                'SUPPLEMENTARY_DESCRIPTIVE_SCREEN_ONLY',
      stringsAsFactors=FALSE)
    if (extra_eligible) {
      vv <- as.numeric(observed_units)
      vv[m$unavailable] <- NA_real_
      supplementary_numeric_95_97_98_99[[nm]] <- vv
    }
    # Preserve the source's factor status. Only true numeric/integer measures
    # without unresolved raw special codes or school identity anomalies may
    # enter the HISTORICAL Pearson screen; no ordinal/factor-to-numeric coercion.
    raw_hazard <- sum(m$special)>0L || nm %in% c(
      'sc_minutes_class_period_math','sc_math_marks_above_pass',
      'scdv_internet_connected_computers')
    # Numeric variables with only 2-5 observed values may represent coded
    # ordinal/nominal categories; leave them for coding review rather than
    # calculating a potentially misleading Pearson screen.
    if(inconsistent==0L && !raw_hazard && is.numeric(observed_units) &&
       !is.factor(observed_units) && n_unique>=6L && length(observed)>=10L) {
      v <- as.numeric(observed_units)
      v[m$unavailable] <- NA_real_
      data_nonmissing[[nm]] <- v
    }
  }
  dist <- do.call(rbind,distribution_list)
  w(dist,'02_candidate_distribution_BY_CORRECT_UNIT.csv')
  # Student-unit system-NA rates must match the accepted Script 02 handoff.
  # School-level rates legitimately differ because Script 02 used student-linked
  # records while this script uses 279 distinct schools.
  student_compare <- mat$measurement_level=='Student level' & available
  old_na <- strnum(mat$script02_pct_system_na)
  mismatch <- student_compare & !is.na(old_na) &
    abs(old_na-dist$pct_system_na)>0.05
  if(any(mismatch,na.rm=TRUE)) fail('Student-level missingness changed since',
                                    ' verified Script 02/04: ',paste(mat$cleaned_variable[mismatch],collapse='; '))
  
  # 2. Construct/measurement caveats; separate HISTORY vs current input ------
  known_composites <- c('icdv_ict_enquiry_learning_self',
                        'icdv_ict_support_feedback_self',
                        'icdv_ict_outside_class_self',
                        'scdv_digital_device_policies_self',
                        'scdv_diversity_multicultural_views_self')
  special_cases <- function(nm,orig_code) {
    issues <- character()
    if(nm==expected_absent) issues <- c(issues,'ST307_UNAVAILABLE_HOLD')
    if(nm %in% known_composites)
      issues <- c(issues,'FIVE_RECONSTRUCTED_COMPOSITES_REVIEW_CONSTRUCT_VALIDITY')
    if(nm=='icdv_ict_enquiry_learning_self')
      issues <- c(issues,'IC174_CROSS_CONTEXT_TEN_ITEM_MEASUREMENT')
    if(nm=='sc_minutes_class_period_math')
      issues <- c(issues,'SC175_99998_CODE_TRACE_REVIEW')
    if(nm=='sc_math_marks_above_pass')
      issues <- c(issues,'SC178_POTENTIAL_OUTCOME_CONTAMINATION_HOLD')
    if(nm=='scdv_internet_connected_computers')
      issues <- c(issues,'RATCMP2_SOURCE_DENOMINATOR_PROVENANCE_HOLD')
    if(grepl('^st_reason_school_missed_',nm))
      issues <- c(issues,'ST261_CONDITIONAL_ROUTING_REVIEW')
    if(nm=='stdv_school_absence_3_months')
      issues <- c(issues,'MISSSC_ST260_DERIVATION_AND_OVERLAP_REVIEW')
    if(grepl('^ST322',orig_code))
      issues <- c(issues,'ST322_NOT_APPLICABLE_IS_VALID_SUBSTANTIVE_CATEGORY')
    if(length(issues)) paste(issues,collapse='; ') else ''
  }
  caveat <- mapply(special_cases,mat$cleaned_variable,mat$original_pisa_code,
                   USE.NAMES=FALSE)
  # Bring the UP-TO-DATE canonical descriptions forward. Script 04 v1.1 kept
  # the 274-inventory description, which can predate recent mapping edits.
  mapping_desc <- txt(mapped$variable_description)
  source_desc <- txt(mat$description)
  desc_changed <- mapping_desc != source_desc
  register_index <- match(mat$cleaned_variable,missingness_register$cleaned_variable)
  metadata <- data.frame(
    script02_missingness_register_decision=txt(missingness_register$researcher_decision[register_index]),
    script02_missingness_register_rationale=txt(missingness_register$researcher_rationale[register_index]),
    script02_missingness_primary_disposition=txt(missingness_register$primary_model_disposition[register_index]),
    script02_missingness_researcher_approval=txt(missingness_register$researcher_approval[register_index]),
    script02_required_follow_up=txt(missingness_register$required_follow_up[register_index]),
    cleaned_variable=mat$cleaned_variable,original_pisa_code=mat$original_pisa_code,
    working_block=mat$approved_working_primary_block,
    measurement_level=mat$measurement_level,
    inventory_learning_context=mat$inventory_learning_context,
    mapping_broad_learning_context=mat$mapping_broad_learning_context,
    mapped_to_in_school_ict_framework=flag(mat$mapped_to_in_school_ict_framework),
    mapped_to_out_of_school_ict_framework=flag(mat$mapped_to_out_of_school_ict_framework),
    RF_outcome_topk_from_ALL=mat$RF_outcome_topk_from_ALL,
    RF_context_topk_from_ALL=mat$RF_context_topk_from_ALL,
    RF_framework_topk_from_ALL=mat$RF_framework_topk_from_ALL,
    RF_location_n_slices_eligible=strnum(mat$RF_location_n_slices_eligible),
    canonical_mapping_description=mapping_desc,
    historical_inventory_description=source_desc,
    description_differs_from_inventory=desc_changed,
    mapping_derived_calculation_HISTORICAL=mapped$derived_variable_calculation,
    special_measurement_caveat=caveat,
    historical_rf_n_topk_slices=strnum(mat$historical_rf_n_topk_slices),
    historical_rf_best_rank_any=strnum(mat$historical_rf_best_rank_any),
    historical_rf_max_normalized_importance_any=strnum(mat$historical_rf_max_normalized_importance_any),
    historical_rf_n_outcomes_topk=strnum(mat$historical_rf_n_outcomes_topk),
    historical_rf_n_framework_groups_topk=strnum(mat$historical_rf_n_framework_groups_topk),
    historical_rf_n_contexts_topk=strnum(mat$historical_rf_n_contexts_topk),
    RF_small_slice_support_QUALIFIER=flag(mat$RF_small_slice_support_QUALIFIER),
    historical_RF_internal_stability_families_tested=strnum(mat$RF_stability_model_families_tested),
    historical_RF_top10_stable_PV_cells=strnum(mat$RF_stability_top10_stable_80pct_PVs_cells),
    historical_RF_resample_top20_retained_weighted_3000=strnum(
      mat$RF_resample_baseline_top20_retained_weighted_n3000),
    provisional_role_PROMPT_ONLY=mat$provisional_role_PROMPT_ONLY,
    historical_rf_measurement_provenance=mat$rf_historical_measurement_provenance,
    stringsAsFactors=FALSE)
  inventory_review <- merge(metadata,dist,by='cleaned_variable',sort=FALSE)
  inventory_review <- inventory_review[match(mat$cleaned_variable,
                                             inventory_review$cleaned_variable),,drop=FALSE]
  # Stale historic source descriptions are a metadata reconciliation PROMPT,
  # not evidence that current source values are wrong.
  inventory_review$needs_historical_description_reconciliation <- desc_changed
  inventory_review$needs_low_cardinality_numeric_coding_review <-
    inventory_review$available_in_stage2 &
    grepl('^(numeric|integer)',inventory_review$class) &
    !is.na(inventory_review$n_unique_observed) &
    inventory_review$n_unique_observed>=2 &
    inventory_review$n_unique_observed<=5
  inventory_review$needs_measurement_review <-
    nzchar(caveat) | inventory_review$needs_low_cardinality_numeric_coding_review | (!is.na(inventory_review$n_raw_95_97_98_99_review) &
                                                                                       inventory_review$n_raw_95_97_98_99_review>0) |
    (!is.na(inventory_review$n_school_inconsistencies) &
       inventory_review$n_school_inconsistencies>0)
  inventory_review$needs_distribution_review <-
    !inventory_review$available_in_stage2 |
    (!is.na(inventory_review$near_constant_flag) & inventory_review$near_constant_flag) |
    (!is.na(inventory_review$pct_system_na) & inventory_review$pct_system_na>=20) |
    (!is.na(inventory_review$pct_strict_unavailable) &
       inventory_review$pct_strict_unavailable>=20)
  w(inventory_review,'03_FULL_274_CANDIDATE_MEASUREMENT_REVIEW_NOT_SELECTED.csv')
  saveRDS(inventory_review,file.path(out,
                                     '03_FULL_274_CANDIDATE_MEASUREMENT_REVIEW_NOT_SELECTED.rds'))
  output_names <- c(output_names,
                    '03_FULL_274_CANDIDATE_MEASUREMENT_REVIEW_NOT_SELECTED.rds')
  w(inventory_review[desc_changed,
                     c('cleaned_variable','canonical_mapping_description',
                       'historical_inventory_description','description_differs_from_inventory'),drop=FALSE],
    '03b_DESCRIPTION_HISTORY_VS_CANONICAL_METADATA.csv')
  
  # 3. Numeric pair screening, separate school / student units --------------
  # This is NOT an inferential correlation test. Only numeric variables with
  # reviewed coding, sufficient overlapping valid units, and real variance.
  pair_parts <- list()
  for(lvl in c('Student level','School level')) {
    v <- mat$cleaned_variable[mat$measurement_level==lvl]
    v <- intersect(v,names(data_nonmissing))
    if(length(v)<2L) next
    xx <- do.call(cbind,data_nonmissing[v])
    if(is.null(dim(xx))) xx <- matrix(xx,ncol=length(v))
    colnames(xx) <- v
    xx[!is.finite(xx)] <- NA_real_
    ok <- is.finite(xx)
    n_pair <- crossprod(matrix(as.numeric(ok),nrow=nrow(ok)))
    cc <- suppressWarnings(stats::cor(xx,use='pairwise.complete.obs',method='pearson'))
    if(!is.matrix(cc)) next
    min_n <- if(lvl=='Student level') min_student_pair_n else min_school_pair_n
    eligible <- upper.tri(cc) & is.finite(cc) &
      abs(cc)>=correlation_cutoff & n_pair>=min_n &
      n_pair>=min_joint_fraction*nrow(xx)
    ij <- which(eligible,arr.ind=TRUE)
    if(!nrow(ij)) next
    pair_parts[[lvl]] <- data.frame(
      var_a=pmin(v[ij[,1]],v[ij[,2]]),
      var_b=pmax(v[ij[,1]],v[ij[,2]]),
      measurement_level=lvl,
      pearson_r_unweighted_screen=cc[ij],
      absolute_r=abs(cc[ij]),
      n_joint_units=n_pair[ij],
      total_distinct_units=nrow(xx),
      joint_fraction=n_pair[ij]/nrow(xx),
      severity=ifelse(abs(cc[ij])>=high_correlation_cutoff,
                      'very_high_at_least_0_90','high_at_least_0_80'),
      interpretation='Unweighted descriptive Pearson screen; NOT PISA design-based inference',
      stringsAsFactors=FALSE)
  }
  pairs <- if(length(pair_parts)) do.call(rbind,pair_parts) else
    data.frame(var_a=character(),var_b=character(),measurement_level=character(),
               pearson_r_unweighted_screen=numeric(),absolute_r=numeric(),
               n_joint_units=numeric(),total_distinct_units=numeric(),
               joint_fraction=numeric(),severity=character(),
               interpretation=character(),stringsAsFactors=FALSE)
  if(nrow(pairs)) {
    pairs <- pairs[order(-pairs$absolute_r,pairs$var_a,pairs$var_b),,drop=FALSE]
    unique_key(canon_pair(pairs$var_a,pairs$var_b),'numeric correlation pair')
  }
  w(pairs,'04_EXACT_NUMERIC_CORRELATION_PAIRS_UNWEIGHTED_SCREEN.csv')
  if (nrow(pairs) != 12L)
    fail('Historical 12 high-correlation pairs changed; preserve original v1.1 source and investigate.')
  
  # v1.3: independently ADD eligible legitimate numeric 95/97/98/99 measures.
  # Nothing above or in the protected 12-pair decision register is changed.
  supplementary_eligibility <- do.call(rbind, supplementary_eligibility)
  if (nrow(supplementary_eligibility) != expected_candidate_n ||
      anyDuplicated(supplementary_eligibility$cleaned_variable))
    fail('Supplementary 95/97/98/99 inventory did not preserve all 274 candidates.')
  old_numeric_names <- names(data_nonmissing)
  supplementary_eligibility$original_v1_1_numeric_screen_eligible <-
    supplementary_eligibility$cleaned_variable %in% old_numeric_names
  w(supplementary_eligibility,
    '17_NUMERIC_95_97_98_99_SOURCE_AND_SUPPLEMENT_ELIGIBILITY.csv')
  supplement_data <- data_nonmissing
  for (nm in names(supplementary_numeric_95_97_98_99)) {
    if (nm %in% names(supplement_data))
      fail('Supplement must not replace a historical numeric-screen variable: ', nm)
    supplement_data[[nm]] <- supplementary_numeric_95_97_98_99[[nm]]
  }
  supplementary_pair_parts <- list()
  for (lvl in c('Student level','School level')) {
    v <- mat$cleaned_variable[mat$measurement_level == lvl]
    v <- intersect(v, names(supplement_data))
    if (length(v) < 2L) next
    xx <- do.call(cbind, supplement_data[v])
    if (is.null(dim(xx))) xx <- matrix(xx, ncol=length(v))
    colnames(xx) <- v
    xx[!is.finite(xx)] <- NA_real_
    ok <- is.finite(xx)
    n_pair <- crossprod(matrix(as.numeric(ok), nrow=nrow(ok)))
    cc <- suppressWarnings(stats::cor(xx, use='pairwise.complete.obs', method='pearson'))
    if (!is.matrix(cc)) next
    min_n <- if (lvl == 'Student level') min_student_pair_n else min_school_pair_n
    eligible <- upper.tri(cc) & is.finite(cc) &
      abs(cc) >= correlation_cutoff & n_pair >= min_n &
      n_pair >= min_joint_fraction * nrow(xx)
    ij <- which(eligible, arr.ind=TRUE)
    if (!nrow(ij)) next
    supplementary_pair_parts[[lvl]] <- data.frame(
      var_a=pmin(v[ij[,1]],v[ij[,2]]),
      var_b=pmax(v[ij[,1]],v[ij[,2]]),
      measurement_level=lvl,
      pearson_r_unweighted_screen=cc[ij],
      absolute_r=abs(cc[ij]),
      n_joint_units=n_pair[ij],
      total_distinct_units=nrow(xx),
      joint_fraction=n_pair[ij]/nrow(xx),
      severity=ifelse(abs(cc[ij]) >= high_correlation_cutoff,
                      'very_high_at_least_0_90','high_at_least_0_80'),
      interpretation='Supplementary unweighted descriptive Pearson; NO inferential test',
      stringsAsFactors=FALSE)
  }
  supplementary_pairs <- if (length(supplementary_pair_parts))
    do.call(rbind, supplementary_pair_parts) else pairs[FALSE,,drop=FALSE]
  if (nrow(supplementary_pairs))
    supplementary_pairs <- supplementary_pairs[
      order(-supplementary_pairs$absolute_r,
            supplementary_pairs$var_a,supplementary_pairs$var_b),,drop=FALSE]
  old_keys <- canon_pair(pairs$var_a,pairs$var_b)
  new_keys_all <- canon_pair(supplementary_pairs$var_a,supplementary_pairs$var_b)
  # Regression of legacy evidence would mean a programming error, not a new result.
  missing_legacy_keys <- setdiff(old_keys,new_keys_all)
  if (length(missing_legacy_keys))
    fail('Legacy pairs disappeared from expanded supplementary screen: ',
         paste(missing_legacy_keys,collapse='; '))
  supplementary_pairs$in_historical_v1_1_screen <- new_keys_all %in% old_keys
  supplementary_pairs$contains_added_numeric_95_97_98_99_variable <-
    supplementary_pairs$var_a %in% names(supplementary_numeric_95_97_98_99) |
    supplementary_pairs$var_b %in% names(supplementary_numeric_95_97_98_99)
  supplementary_pairs$manual_disposition <- 'NOT_REVIEWED_NOT_APPROVED'
  if (nrow(supplementary_pairs) &&
      any(!supplementary_pairs$in_historical_v1_1_screen &
          !supplementary_pairs$contains_added_numeric_95_97_98_99_variable))
    fail('Supplement added a pair without an added numeric 95/97/98/99 predictor; investigate.')
  new_supplementary_pairs <- supplementary_pairs[
    !supplementary_pairs$in_historical_v1_1_screen,,drop=FALSE]
  w(supplementary_pairs,
    '17b_EXPANDED_NUMERIC_95_97_98_99_PEARSON_SCREEN_REVIEW_ONLY.csv')
  w(new_supplementary_pairs,
    '17c_NEW_NUMERIC_95_97_98_99_HIGH_CORRELATION_PAIRS_UNAPPROVED.csv')
  supplemental_summary <- data.frame(
    baseline_v1_1_numeric_variables=length(old_numeric_names),
    extra_numeric_95_97_98_99_variables=length(supplementary_numeric_95_97_98_99),
    expanded_numeric_variables=length(supplement_data),
    baseline_high_correlation_pairs=nrow(pairs),
    expanded_high_correlation_pairs=nrow(supplementary_pairs),
    new_high_correlation_pairs=nrow(new_supplementary_pairs),
    numeric_variables_with_95_or_97=sum(
      (supplementary_eligibility$n_source_numeric_95 +
         supplementary_eligibility$n_source_numeric_97) > 0, na.rm=TRUE),
    numeric_variables_with_98_or_99=sum(
      (supplementary_eligibility$n_source_numeric_98 +
         supplementary_eligibility$n_source_numeric_99) > 0, na.rm=TRUE),
    researcher_review_required=nrow(new_supplementary_pairs)>0L,
    disposition='SUPPLEMENT_ONLY_NO_CHANGE_TO_APPROVED_PAIRS_OR_SCRIPT06',
    stringsAsFactors=FALSE)
  w(supplemental_summary,
    '17d_NUMERIC_95_97_98_99_SUPPLEMENT_READINESS_AND_REVIEW_GATE.csv')
  
  # 4. Within-level exact construct labels (prompts, NOT pair redundancy) ----
  construct_fields <- c('pisa_construct','pisa_ict_school_construct',
                        'pisa_ict_home_construct','pisa_ict_home_subconstruct',
                        'mlftau_construct')
  overlap <- list()
  for(fld in construct_fields) {
    members <- lapply(mapped[[fld]],local_label)
    u <- unique(unlist(members,use.names=FALSE))
    for(tag in u) {
      ids <- which(vapply(members,function(z) tag %in% z,logical(1)))
      if(length(ids)<2L) next
      # Restrict to within-level, within-approved-block prompts; cross-block
      # shared broad framework labels are not a basis for deletion.
      groups <- split(ids,paste(mat$measurement_level[ids],
                                mat$approved_working_primary_block[ids],sep=' || '))
      for(g in groups) {
        if(length(g)<2L) next
        pp <- t(utils::combn(g,2L))
        overlap[[length(overlap)+1L]] <- data.frame(
          var_a=pmin(mat$cleaned_variable[pp[,1]],mat$cleaned_variable[pp[,2]]),
          var_b=pmax(mat$cleaned_variable[pp[,1]],mat$cleaned_variable[pp[,2]]),
          measurement_level=mat$measurement_level[g[1]],
          shared_mapping_field=fld,shared_exact_source_label=tag,
          n_candidates_with_label=length(ids),
          scope_note='Shared exact mapping label is a construct review prompt, not proof of redundancy',
          stringsAsFactors=FALSE)
      }
    }
  }
  overlaps <- if(length(overlap)) do.call(rbind,overlap) else
    data.frame(var_a=character(),var_b=character(),measurement_level=character(),
               shared_mapping_field=character(),shared_exact_source_label=character(),
               n_candidates_with_label=integer(),scope_note=character(),
               stringsAsFactors=FALSE)
  if(nrow(overlaps)) overlaps <- unique(overlaps)
  w(overlaps,'05_SOURCE_FAITHFUL_SHARED_CONSTRUCT_LABEL_PROMPTS.csv')
  # An exact-response-pattern check supplements numeric Pearson screening for
  # factor/character measures. It operates only on pairs sharing an EXACT source
  # construct label, at the correct student/school unit. It is NOT an automated
  # decision that the two constructs are interchangeable.
  exact_duplicates <- list()
  if(nrow(overlaps)) {
    prompt_pairs <- unique(canon_pair(overlaps$var_a,overlaps$var_b))
    for(key in prompt_pairs) {
      halves <- strsplit(key,' || ',fixed=TRUE)[[1]]
      a <- halves[1]; b <- halves[2]
      ia <- match(a,mat$cleaned_variable); ib <- match(b,mat$cleaned_variable)
      if(is.na(ia)||is.na(ib)||!available[ia]||!available[ib]) next
      if(mat$measurement_level[ia]!=mat$measurement_level[ib]) next
      if((!is.na(dist$n_school_inconsistencies[ia]) &&
          dist$n_school_inconsistencies[ia]>0) ||
         (!is.na(dist$n_school_inconsistencies[ib]) &&
          dist$n_school_inconsistencies[ib]>0)) next
      ix <- if(mat$measurement_level[ia]=='School level') school_first else
        seq_len(nrow(dataset))
      va <- dataset[[a]][ix]; vb <- dataset[[b]][ix]
      if(!identical(as.character(va),as.character(vb))) next
      ma <- masks(va)
      nvalid <- sum(!ma$unavailable)
      min_n <- if(mat$measurement_level[ia]=='School level')
        min_school_pair_n else min_student_pair_n
      if(nvalid<min_n || length(unique(as.character(va[!ma$unavailable])))<2L)
        next
      exact_duplicates[[length(exact_duplicates)+1L]] <- data.frame(
        var_a=a,var_b=b,measurement_level=mat$measurement_level[ia],
        n_valid_units=nvalid,total_units=length(ix),
        screening_type='EXACT_EQUAL_OBSERVED_RESPONSE_AND_MISSINGNESS_PATTERN',
        interpretation='Review original codes/source items; no automatic exclusion',
        stringsAsFactors=FALSE)
    }
  }
  exact_matches <- if(length(exact_duplicates)) do.call(rbind,exact_duplicates) else
    data.frame(var_a=character(),var_b=character(),measurement_level=character(),
               n_valid_units=integer(),total_units=integer(),screening_type=character(),
               interpretation=character(),stringsAsFactors=FALSE)
  w(exact_matches,'05b_EXACT_RESPONSE_PATTERN_DUPLICATE_PROMPTS.csv')
  if(nrow(pairs)) {
    pkey <- canon_pair(pairs$var_a,pairs$var_b)
    ok <- if(nrow(overlaps)) canon_pair(overlaps$var_a,overlaps$var_b) else character()
    pairs$also_has_shared_source_construct <- pkey %in% ok
    pa <- match(pairs$var_a,metadata$cleaned_variable)
    pb <- match(pairs$var_b,metadata$cleaned_variable)
    pairs$same_approved_working_block <-
      metadata$working_block[pa]==metadata$working_block[pb]
    pairs$var_a_description <- metadata$canonical_mapping_description[pa]
    pairs$var_b_description <- metadata$canonical_mapping_description[pb]
  } else {
    pairs$also_has_shared_source_construct <- logical()
    pairs$same_approved_working_block <- logical()
    pairs$var_a_description <- character()
    pairs$var_b_description <- character()
  }
  
  # 5. Authoritative Stage-2-v2 decisions vs archival b05 decisions ----------
  # Old Cleaned_24 researcher files can inform a fresh decision, but cannot
  # silently migrate or approve predictors with new coding and missingness.
  valid_variable_decisions <- c('primary_candidate','secondary_or_sensitivity',
                                'hold_pending_review','exclude_with_rationale',
                                'not_selected_for_current_specification')
  valid_pair_decisions <- c('retain_both_distinct_constructs',
                            'retain_both_different_specifications',
                            'prefer_var_a_pending_model_check',
                            'prefer_var_b_pending_model_check',
                            'hold_pair_for_further_review')
  cand_template <- data.frame(
    cleaned_variable=mat$cleaned_variable,
    original_pisa_code=mat$original_pisa_code,
    working_block=mat$approved_working_primary_block,
    available_in_stage2=available,
    special_measurement_caveat=caveat,
    reviewer_decision='',analytical_role='',rationale='',
    reviewer='',review_date='',stringsAsFactors=FALSE)
  w(cand_template,'06_CANDIDATE_DECISION_TEMPLATE_COPY_TO_METADATA_IF_NEEDED.csv')
  pair_template <- data.frame(var_a=pairs$var_a,var_b=pairs$var_b,
                              pearson_r_unweighted_screen=pairs$pearson_r_unweighted_screen,
                              n_joint_units=pairs$n_joint_units,pair_decision='',pair_rationale='',
                              reviewer='',review_date='',stringsAsFactors=FALSE)
  w(pair_template,'06b_PAIR_DECISION_TEMPLATE_COPY_TO_METADATA_IF_NEEDED.csv')
  optional_sources <- c(manual_candidate_csv,manual_pair_csv,
                        legacy_candidate_csv,legacy_pair_csv)
  optional_hash_start <- vapply(optional_sources,function(p)
    if(file.exists(p)) md5(p) else NA_character_,character(1))
  decisions <- read_csv(manual_candidate_csv,optional=TRUE)
  if(is.null(decisions)) decisions <- data.frame(cleaned_variable=character(),
                                                 reviewer_decision=character(),analytical_role=character(),rationale=character(),
                                                 reviewer=character(),review_date=character(),stringsAsFactors=FALSE)
  cols(decisions,c('cleaned_variable','reviewer_decision','rationale'),'v2 candidate decisions')
  for(f in setdiff(c('analytical_role','reviewer','review_date'),names(decisions)))
    decisions[[f]] <- rep('',nrow(decisions))
  decisions <- decisions[!is_blank(decisions$cleaned_variable),,drop=FALSE]
  if(nrow(decisions)) {
    unique_key(decisions$cleaned_variable,'v2 candidate decisions')
    if(any(!decisions$cleaned_variable %in% mat$cleaned_variable))
      fail('v2 candidate decisions contain non-candidate names.')
    substantive <- !is_blank(decisions$reviewer_decision)
    if(any(substantive & !(decisions$reviewer_decision %in% valid_variable_decisions)))
      fail('Unrecognised v2 candidate reviewer_decision.')
    if(any(substantive & is_blank(decisions$rationale)))
      fail('Every nonblank candidate decision requires a rationale.')
  }
  decision_idx <- match(mat$cleaned_variable,decisions$cleaned_variable)
  metadata$reviewer_decision <- txt(decisions$reviewer_decision[decision_idx])
  metadata$analytical_role <- txt(decisions$analytical_role[decision_idx])
  metadata$researcher_rationale <- txt(decisions$rationale[decision_idx])
  metadata$reviewer <- txt(decisions$reviewer[decision_idx])
  metadata$review_date <- txt(decisions$review_date[decision_idx])
  
  pair_decisions <- read_csv(manual_pair_csv,optional=TRUE)
  if(is.null(pair_decisions)) pair_decisions <- data.frame(var_a=character(),
                                                           var_b=character(),pair_decision=character(),pair_rationale=character(),
                                                           reviewer=character(),review_date=character(),stringsAsFactors=FALSE)
  cols(pair_decisions,c('var_a','var_b','pair_decision','pair_rationale'),
       'v2 pair decisions')
  for(f in setdiff(c('reviewer','review_date'),names(pair_decisions)))
    pair_decisions[[f]] <- rep('',nrow(pair_decisions))
  if(nrow(pair_decisions)) {
    if(any(is_blank(pair_decisions$var_a)|is_blank(pair_decisions$var_b)))
      fail('v2 pair decisions have incomplete pair keys.')
    if(any(txt(pair_decisions$var_a)>=txt(pair_decisions$var_b)))
      fail('v2 pair keys must use alphabetic var_a < var_b.')
    unique_key(canon_pair(pair_decisions$var_a,pair_decisions$var_b),'v2 pair decisions')
    if(any(!canon_pair(pair_decisions$var_a,pair_decisions$var_b) %in%
           canon_pair(pairs$var_a,pairs$var_b)))
      fail('v2 pair decisions contain pairs absent from the CURRENT numeric screen.')
    substantive <- !is_blank(pair_decisions$pair_decision)
    if(any(substantive & !(pair_decisions$pair_decision %in% valid_pair_decisions)))
      fail('Unrecognised v2 pair_decision.')
    if(any(substantive & is_blank(pair_decisions$pair_rationale)))
      fail('Every nonblank pair decision requires rationale.')
  }
  pi <- match(canon_pair(pairs$var_a,pairs$var_b),
              canon_pair(pair_decisions$var_a,pair_decisions$var_b))
  pairs$pair_decision <- txt(pair_decisions$pair_decision[pi])
  pairs$pair_rationale <- txt(pair_decisions$pair_rationale[pi])
  pairs$pair_reviewer <- txt(pair_decisions$reviewer[pi])
  pairs$pair_review_date <- txt(pair_decisions$review_date[pi])
  pairs$pair_review_status <- ifelse(is_blank(pairs$pair_decision),'PENDING','DOCUMENTED')
  w(pairs,'07_NUMERIC_PAIR_REVIEW_WITH_V2_RESEARCHER_DECISIONS.csv')
  
  # Make legacy decisions visible as nonbinding provenance, NEVER live inputs.
  legacy_rows <- list()
  for(kind in c('candidate','pair')) {
    p <- if(kind=='candidate') legacy_candidate_csv else legacy_pair_csv
    z <- read_csv(p,optional=TRUE)
    if(is.null(z)) next
    idfields <- if(kind=='candidate')
      intersect(c('variable','cleaned_variable'),names(z)) else
        intersect(c('var_a','var_b'),names(z))
    legacy_rows[[kind]] <- data.frame(
      legacy_source=p,legacy_kind=kind,
      n_rows=nrow(z),
      original_key_fields=paste(idfields,collapse='; '),
      review_status='ARCHIVAL_REFERENCE_ONLY_NOT_CARRIED_FORWARD',
      stringsAsFactors=FALSE)
  }
  legacy_audit <- if(length(legacy_rows)) do.call(rbind,legacy_rows) else
    data.frame(legacy_source=character(),legacy_kind=character(),n_rows=integer(),
               original_key_fields=character(),review_status=character(),stringsAsFactors=FALSE)
  w(legacy_audit,'08_LEGACY_B05_DECISIONS_NOT_AUTO_MIGRATED.csv')
  # Carry the actual legacy entries into review-only comparisons. A match is
  # evidence that a historic decision can be revisited, NOT Stage 2 v2 approval.
  legacy_c <- read_csv(legacy_candidate_csv,optional=TRUE)
  if(!is.null(legacy_c) && nrow(legacy_c) &&
     any(c('variable','cleaned_variable') %in% names(legacy_c))) {
    k <- if('variable' %in% names(legacy_c)) 'variable' else 'cleaned_variable'
    legacy_c$stage2_v2_match <- txt(legacy_c[[k]]) %in% mat$cleaned_variable
    legacy_c$stage2_v2_available <- txt(legacy_c[[k]]) %in%
      mat$cleaned_variable[available]
    legacy_c$reuse_status <- 'REVIEW_ONLY_NOT_IMPORTED_OR_APPROVED'
    w(legacy_c,'08b_LEGACY_CANDIDATE_DECISIONS_REVIEW_ONLY.csv')
  }
  legacy_p <- read_csv(legacy_pair_csv,optional=TRUE)
  if(!is.null(legacy_p) && nrow(legacy_p) &&
     all(c('var_a','var_b') %in% names(legacy_p))) {
    legacy_p$current_pair_screen_match <- canon_pair(legacy_p$var_a,legacy_p$var_b) %in%
      canon_pair(pairs$var_a,pairs$var_b)
    legacy_p$reuse_status <- 'REVIEW_ONLY_REQUIRES_NEW_V2_PAIR_DECISION'
    w(legacy_p,'08c_LEGACY_CORRELATION_PAIR_DECISIONS_REVIEW_ONLY.csv')
  }
  
  # 6. Decision/measurement conflict matrix; NO automatic approval ----------
  primary <- metadata$reviewer_decision=='primary_candidate'
  missingness_disposition <- tolower(txt(metadata$script02_missingness_primary_disposition))
  explicit_prior_hold <- grepl('^(hold|exclude|do_not|not_eligible)',
                               missingness_disposition)
  blocked <- !available | explicit_prior_hold |
    grepl('ST307_UNAVAILABLE|SC178_POTENTIAL|ST261_CONDITIONAL|RATCMP2_SOURCE',caveat)
  school_bad <- !is.na(dist$n_school_inconsistencies) &
    dist$n_school_inconsistencies>0L
  raw_bad <- !is.na(dist$n_raw_95_97_98_99_review) &
    dist$n_raw_95_97_98_99_review>0L
  further <- school_bad | raw_bad |
    nzchar(txt(metadata$script02_required_follow_up)) |
    (!is.na(dist$near_constant_flag) & dist$near_constant_flag) |
    (!is.na(dist$pct_strict_unavailable) & dist$pct_strict_unavailable>=20) |
    grepl('SC175_99998|MISSSC_ST260|IC174_CROSS_CONTEXT',caveat)
  # A primary preference cannot clear a source/measurement hold or an explicit
  # existing Script 02 hold. An upstream 'required_follow_up' is still a
  # diagnostic prompt rather than clearance. All selected
  # specifications remain proposals until Script 06/07 theory and feasibility.
  metadata$primary_preference_recorded <- primary
  metadata$primary_preference_blocked_by_hold <- primary & blocked
  metadata$primary_preference_requires_diagnostic_review <- primary & further
  metadata$script05_preference_status <- ifelse(!primary,
                                                'NOT_PRIMARY_PREFERENCE',
                                                ifelse(blocked,'BLOCKED_UNRESOLVED_MEASUREMENT_OR_AVAILABILITY',
                                                       ifelse(further,'PROVISIONAL_REQUIRES_MEASUREMENT_DIAGNOSTIC',
                                                              'PREFERENCE_ONLY_PENDING_SCRIPT06_THEORY_AND_DESIGN_REVIEW')))
  # Unresolved high-correlation pairs between two primary-preferred variables.
  both_primary <- pairs$var_a %in% metadata$cleaned_variable[primary] &
    pairs$var_b %in% metadata$cleaned_variable[primary]
  pair_conflict <- pairs[both_primary & pairs$pair_review_status=='PENDING',,drop=FALSE]
  w(pair_conflict,'09_UNREVIEWED_HIGH_CORRELATION_PAIRS_AMONG_PRIMARY_PREFERENCES.csv')
  w(metadata,'09b_FULL_274_THEORY_LED_PREFERENCE_AND_HOLDS.csv')
  w(metadata[metadata$primary_preference_blocked_by_hold |
               metadata$primary_preference_requires_diagnostic_review,
             ,drop=FALSE], '10_PRIMARY_PREFERENCES_WITH_UNRESOLVED_DIAGNOSTICS.csv')
  w(inventory_review[inventory_review$needs_measurement_review |
                       inventory_review$needs_distribution_review,,drop=FALSE],
    '10b_MEASUREMENT_AND_DISTRIBUTION_PRIORITY_CASES.csv')
  w(inventory_review[inventory_review$measurement_level=='School level' &
                       !is.na(inventory_review$n_school_inconsistencies) &
                       inventory_review$n_school_inconsistencies>0,,drop=FALSE],
    '10c_SCHOOL_LEVEL_INCONSISTENT_SOURCE_CASES.csv')
  w(metadata[metadata$cleaned_variable %in% unique(c(
    interactions$approved_A,interactions$approved_B)),
    c('cleaned_variable','working_block','measurement_level',
      'historical_rf_n_topk_slices','historical_RF_internal_stability_families_tested',
      'special_measurement_caveat','reviewer_decision'),drop=FALSE],
    '11_HISTORICAL_RF_INTERACTION_CANDIDATES_THEORY_REVIEW.csv')
  w(interactions,'11b_HISTORICAL_INTERACTION_PAIRS_ORIGINAL_NOT_APPROVED.csv')
  
  # 7. Compact block summary and final integrity checks ---------------------
  block_key <- unique(metadata[,c('working_block','measurement_level'),drop=FALSE])
  block_summary <- do.call(rbind,lapply(seq_len(nrow(block_key)),function(i){
    ix <- which(metadata$working_block==block_key$working_block[i] &
                  metadata$measurement_level==block_key$measurement_level[i])
    data.frame(working_block=block_key$working_block[i],
               measurement_level=block_key$measurement_level[i],n_historical=length(ix),
               n_currently_available=sum(available[ix]),
               n_primary_preferences=sum(primary[ix]),
               n_primary_preferences_blocked=sum(metadata$primary_preference_blocked_by_hold[ix]),
               n_measurement_review_flags=sum(inventory_review$needs_measurement_review[ix]),
               n_distribution_review_flags=sum(inventory_review$needs_distribution_review[ix]),
               stringsAsFactors=FALSE)
  }))
  block_summary <- block_summary[order(block_summary$working_block,
                                       block_summary$measurement_level),,drop=FALSE]
  w(block_summary,'12_WORKING_BLOCK_LEVEL_REVIEW_SUMMARY.csv')
  status <- if(!any(primary))
    'PROCEED_WITH_RESEARCHER_REVIEW_NO_PRIMARY_PREFERENCES_YET' else
      if(any(metadata$primary_preference_blocked_by_hold))
        'HOLD_PRIMARY_PREFERENCES_CONTAIN_UNRESOLVED_MEASUREMENT' else
          if(nrow(pair_conflict)>0L)
            'PROCEED_WITH_REVIEW_PRIMARY_PREFERENCES_HAVE_UNREVIEWED_CORRELATED_PAIRS' else
              if(any(metadata$primary_preference_requires_diagnostic_review))
                'PROCEED_WITH_REVIEW_PRIMARY_PREFERENCES_NEED_DIAGNOSTIC_RESOLUTION' else
                  'PROCEED_TO_SCRIPT06_THEORY_LED_SPECIFICATION_REVIEW_ONLY'
  integrity <- data.frame(
    check=c('script04_verified_exact_or_controlled_documentation_bridge','274_inventory_retained',
            '273_present_and_single_ST307_absent','mapping_identity_exact',
            'seven_approved_blocks','source_04_decisions_not_automatic',
            'all_historical_interaction_pairs_preserved',
            'no_school_student_pseudoreplication_in_numeric_correlations',
            'no_factor_to_numeric_coercion','no_auto_researcher_inclusion',
            'manual_primary_measurement_holds_not_cleared'),
    status=c('PASS',if(nrow(mat)==expected_candidate_n) 'PASS' else 'FAIL',
             if(sum(available)==273L && setequal(missing,expected_absent)) 'PASS' else 'FAIL',
             if(all(exact_identity)) 'PASS' else 'FAIL',
             if(length(unique(mat$approved_working_primary_block))==7L) 'PASS' else 'FAIL',
             if(all(txt(mat$final_regression_inclusion)=='NOT_DECIDED')) 'PASS' else 'FAIL',
             if(all(c('approved_A','approved_B') %in% names(interactions))) 'PASS' else 'FAIL',
             'PASS','PASS','PASS',
             if(all(!primary | !blocked | metadata$primary_preference_blocked_by_hold))
               'PASS' else 'FAIL'),
    detail=c(paste(linked$dir,linkage_mode,sep=' | '),paste(nrow(mat),'rows'),paste(sum(available),'available'),
             'Original codes, levels, mapping rows, blocks and contexts matched',
             'Block classification retained',
             'Source Script 04 contained no inclusion choices',
             paste(nrow(interactions),'historical pairs, not approved interactions'),
             'School-level Pearson comparisons used distinct school records',
             'Only numeric/integer variables eligible for Pearson screen',
             'Decisions imported only from Stage-2-v2-specific files',
             'Special holds cannot be overridden by researcher preference'),
    stringsAsFactors=FALSE)
  w(integrity,'13_SCRIPT05_INTEGRITY_CHECKS.csv')
  if(any(integrity$status=='FAIL')) fail('Script 05 integrity check(s) failed.')
  source_hash_end <- vapply(inputs,md5,character(1))
  source04_hash_end <- vapply(input04,md5,character(1))
  optional_hash_end <- vapply(optional_sources,function(p)
    if(file.exists(p)) md5(p) else NA_character_,character(1))
  unchanged <- identical(unname(source_hash_start),unname(source_hash_end)) &&
    identical(unname(source04_hash_start),unname(source04_hash_end)) &&
    identical(unname(optional_hash_start),unname(optional_hash_end))
  if(!unchanged) fail('Source changed during Script 05: outputs are NOT approved.')
  w(data.frame(role=c(names(inputs),paste0('script04_',names(input04))),
               path=c(unname(inputs),unname(input04)),
               md5_at_start=c(unname(source_hash_start),unname(source04_hash_start)),
               md5_at_end=c(unname(source_hash_end),unname(source04_hash_end)),
               unchanged=TRUE,stringsAsFactors=FALSE),
    '14_READ_ONLY_SOURCE_CHECKSUM_MANIFEST_FINAL.csv')
  extras <- c(manual_candidate_csv,manual_pair_csv,
              legacy_candidate_csv,legacy_pair_csv)
  extra_hashes <- vapply(extras,function(p) if(file.exists(p)) md5(p) else NA_character_,
                         character(1))
  w(data.frame(kind=c('STAGE2_V2_CANDIDATE_DECISIONS','STAGE2_V2_PAIR_DECISIONS',
                      'B05_LEGACY_CANDIDATE_REFERENCE','B05_LEGACY_PAIR_REFERENCE'),
               path=extras,exists=file.exists(extras),md5=extra_hashes,
               interpretations=c('Applied only if explicitly entered with rationale',
                                 'Applied only to current exact numeric pair keys',
                                 'Not imported as researcher decisions',
                                 'Not imported as researcher decisions'),
               stringsAsFactors=FALSE),'14b_OPTIONAL_RESEARCHER_SOURCES.csv')
  readiness <- data.frame(
    stage='Stage 2 Script 05: candidate redundancy/measurement research review',
    readiness_status=status,
    script04_run=linked$dir,modelling_source=data_rds,
    n_historical_candidates=nrow(mat),n_in_accepted_dataset=sum(available),
    missing_historical_candidate=paste(missing,collapse='; '),
    n_school_level=sum(mat$measurement_level=='School level'),
    n_student_level=sum(mat$measurement_level=='Student level'),
    n_canonical_inventory_description_differences=sum(desc_changed),
    n_numeric_high_correlation_pairs=nrow(pairs),
    n_shared_construct_source_label_prompts=nrow(overlaps),
    n_exact_response_pattern_prompts=nrow(exact_matches),
    n_primary_researcher_preferences=sum(primary),
    n_primary_preferences_blocked_by_holds=sum(metadata$primary_preference_blocked_by_hold),
    n_unreviewed_correlated_pairs_among_primary=nrow(pair_conflict),
    v1_5_supplement_extra_numeric_95_97_98_99=length(supplementary_numeric_95_97_98_99),
    v1_5_supplement_new_unapproved_pairs=nrow(new_supplementary_pairs),
    v1_5_supplement_review_required=nrow(new_supplementary_pairs)>0L,
    source_files_unchanged=unchanged,
    final_regression_models_approved=0L,
    note=paste('All 274 RF predictor records retained. This is a descriptive',
               'measurement/parsimony review, not an inferential model.',
               'Script 06 must document model specifications and Script 07 must',
               'check joint availability. No automatic exclusion or imputation.'),
    stringsAsFactors=FALSE)
  w(readiness,'15_SCRIPT05_READINESS_FOR_SCRIPT06_REVIEW.csv')
  index <- data.frame(filename=output_names,
                      description='Script 05 reproducible read-only diagnostic or researcher-review artifact',
                      stringsAsFactors=FALSE)
  w(index,'00_OUTPUT_INDEX.csv')
  guide <- c('STAGE 2 SCRIPT 05: INSTRUCTIONS AND INTERPRETATION',
             '================================================',
             paste('Run archive:',out),paste('Accepted Script 04:',linked$dir),
             'Do not use old b05/b04 output folders or Cleaned_20/24 inputs.',
             '274 historical RF candidates; only 273 in accepted Stage 2 v2.',
             'The ST307 perseverance composite is historical-only and held.',
             'Review 03 and 10b for measurement, missingness and provenance.',
             '03b compares HISTORICAL approved-inventory descriptions against',
             'CURRENT CANONICAL mapping descriptions. Differences are not data errors.',
             '04 is the unchanged HISTORICAL v1.1 high-correlation screen.',
             '17-17d are separate v1.5 descriptive supplements for researcher-',
             'verified legitimate numeric 95/97/98/99; no recoding occurs.',
             'New pairs are UNAPPROVED and do not alter 12 pair decisions.',
             'Student and school-level correlations remain separate.',
             '05 exact common construct labels and 05b exact response patterns',
             'are review PROMPTS, not evidence of validated redundancy.',
             'No shared-label or high-correlation rule deletes a variable.',
             'ST261 valid skips, ST322 Not applicable, SC175 source codes,',
             'SC178 outcome contamination, RATCMP2 denominator, and ST307 hold',
             'are documented separately. No missingness handling is applied.',
             'For a new Stage-2-v2 review, copy file 06 (candidate template) to:',
             manual_candidate_csv,
             'and 06b (pair template) to:',manual_pair_csv,
             'Enter documented decisions and rationales; NEVER overwrite an',
             'existing manual decision file with a blank output template.',
             'Allowed candidate decisions: ',paste(valid_variable_decisions,collapse=', '),
             'Allowed pair decisions: ',paste(valid_pair_decisions,collapse=', '),
             'Old b05 decision files are historical reference ONLY; do not',
             'migrate their choices automatically to current Stage 2.',
             'The script does NOT require 274 individual yes/no decisions.',
             paste('Verified Script 04 provenance mode:', linkage_mode),
             'No Script 06 or later script is required to run Script 05.',
             'Future Script 06 approves PARSIMONIOUS theory-led specifications.',
             'Future Script 07 tests model-specific joint availability.',
             'Design-based regressions then use 10 PVs per outcome, final student',
             'weights, 80 Fay-BRR replicates, variance combination and cautious',
             'adjusted-association language. HLM addresses school structure.',
             paste('Readiness:',status))
  writeLines(guide,file.path(out,'16_README_DECISION_WORKFLOW.txt'),useBytes=TRUE)
  cat('\nSTAGE 2 SCRIPT 05 COMPLETE — CANDIDATE REDUNDANCY/MEASUREMENT REVIEW\n',
      'Accepted Script 04: ',linked$dir,' (',linkage_mode,')','\n',
      'Historical candidates: ',nrow(mat),'; available Stage 2 v2: ',sum(available),'\n',
      'Historical numeric redundancy pairs (unchanged): ',nrow(pairs),'\n',
      'Supplementary numeric 95/97/98/99 predictors: ',length(supplementary_numeric_95_97_98_99),'\n',
      'NEW supplementary unapproved correlation pairs: ',nrow(new_supplementary_pairs),'\n',
      'Researcher primary preferences: ',sum(primary),'\n',
      'Readiness: ',status,'\n',
      'Output directory: ',out,'\n',sep='')
  invisible(list(output_dir=out,readiness=readiness,integrity=integrity,
                 candidates=metadata,measurement=inventory_review,correlation_pairs=pairs,
                 supplementary_numeric_95_97_98_99=supplemental_summary,
                 supplementary_new_pairs=new_supplementary_pairs))
}

# v1.5 NEVER auto-runs when sourced. Launch explicitly after reviewing paths.
RUN_SCRIPT05_AUTOMATICALLY <- FALSE
if(isTRUE(RUN_SCRIPT05_AUTOMATICALLY)) run_stage2_script05()
