# =============================================================================
# STAGE 2 / PISA 2022 THAILAND — SCRIPT 06 (v1.6.1, 15 November 2026)
# CROSS-BLOCK MODEL-READINESS AND PARSIMONY AUDIT
# =============================================================================
# PURPOSE
#   Make the transition from researcher-supervised Script 05 measurement and
#   redundancy decisions to feasible, THEORY-LED candidate MODEL SCENARIOS.
#   This script is a read-only audit: NO regressions, hypothesis tests,
#   coefficient screening, automatic model selection, imputation, recoding,
#   sample deletion or modification of authoritative metadata / datasets.
#
# AUTHORITATIVE INPUTS
#   - Stage 2 v2.1 RDS (targeted RATCMP2 reconstruction; retains source names)
#   - Immutable Stage 2 v2 RDS, for explicit independent v2 -> v2.1 bridge
#   - 274-candidate inventory and current seven-block researcher decisions
#   - 12 approved pairwise decisions (distinct from candidate decisions)
#   - Script 02 missingness-decision register; canonical mapping (read-only)
#   - Verified Script 05 v1.5 descriptive and supplementary output (v2)
#   - Dataset version register documenting Script 05b/05c independent checks
#
# Stage boundaries:
#   Script 05: measurement eligibility and pairwise redundancy decisions
#   Script 06: tentative formula/scenario construction and model-feasibility
#              diagnostics; researcher review of competing specifications
#   Script 07: confirm FINAL specifications, denominator/missingness decisions,
#              and produce design-ready analytic objects as appropriate
#   Subsequent scripts: design-based regression using 10 PVs/outcome, final
#              student weight, 80 BRR-Fay replicates (Fay factor .5), proper
#              variance estimation and plausible-value pooling; secondary HLM
#              for nested student/school structures, NOT an unqualified
#              replacement for PISA design-based population inference.
#
# Historical RF ranks/recurrence are exploratory predictive salience and do
# NOT establish direction, adjusted association, effect size, significance,
# causality, or importance in a population-regression model.
#
# IMPORTANT: Historical RF rankings for the reconstructed '_self' composites
# were NOT independently recomputed on v2.1; the absent perseverance composite
# ST307 is held out. Questionnaire valid_skip / random_skip / Not applicable
# must not be silently imputed or treated as generic substantive responses.
#
# USAGE: run from PhD project root, with base R only:
#   source('scripts/.../06_cross_block_model_readiness_parsimony_audit.R')
#   # auto-runs, or set RUN_SCRIPT06_AUTOMATICALLY <- FALSE before sourcing.
#   # Custom paths: run_stage2_script06(...)
# OUTPUT: unique audit run under
#   output/private/inferential_modeling/2022/cross_block_model_readiness/
# Source files and previous output archives NEVER overwritten.
# =============================================================================

run_stage2_script06 <- function(
    data_v21_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2_1.rds',
    data_v2_rds = 'data/private/processed/2022/pisa2022_stage2_inferential_base_v2.rds',
    inventory_csv = 'data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv',
    mapping_csv = 'data/private/metadata/2022/pisa2022_variable_mapping_table_final.csv',
    missingness_csv = 'data/private/metadata/2022/stage2_missingness_decision_register.csv',
    candidate_decisions_csv = 'data/private/metadata/2022/stage2_v2_script05_candidate_decisions.csv',
    pair_decisions_csv = 'data/private/metadata/2022/stage2_v2_script05_pair_decisions.csv',
    version_register_csv = 'data/private/metadata/2022/stage2_dataset_version_register.csv',
    script05_root = 'output/private/inferential_modeling/2022/candidate_redundancy_measurement_review',
    output_root = 'output/private/inferential_modeling/2022/cross_block_model_readiness',
    expected_v2_hash = 'f13daa91d211bde05b58999db821ce9c',
    expected_v21_hash = 'e091b85fba2b2962949f4538dc26d961',
    # Script 05 v1.5 and this script both use the SAME final canonical
    # mapping. Four corrected derived-calculation descriptions are retained;
    # both ICTFEED variants have approved cross-context In and Out labels.
    # Mapping bytes are pinned. Do not change hash without reviewing metadata.
    expected_mapping_hash = 'd07f8c2c936de3714bc381f1723be587',
    previous_script05_mapping_hash = 'd07f8c2c936de3714bc381f1723be587',
    expected_n_students = 8096L, expected_n_schools = 279L,
    min_scenario_schools_for_review = 100L,
    minimum_school_category_n_for_review = 10L,
    min_scenario_unweighted_retention = 0.75,
    verify_v2_to_v21_columns = TRUE,
    require_accepted_script05_archive = TRUE,
    require_approved_pair_decisions = TRUE
) {
  fail <- function(...) stop(paste0(...), call. = FALSE)
  fmt <- function(x) { x <- as.character(x); x[is.na(x)] <- ''; trimws(x) }
  blank <- function(x) !nzchar(fmt(x))
  flag <- function(x) toupper(fmt(x)) %in% c('TRUE','T','YES','Y','1')
  md5 <- function(p) {
    if (!file.exists(p)) fail('Missing required source: ', p)
    z <- unname(tools::md5sum(p))
    if (length(z)!=1L || is.na(z)) fail('Cannot checksum source: ', p)
    as.character(z)
  }
  csv_in <- function(p) {
    if (!file.exists(p)) fail('Required metadata CSV not found: ', p)
    # The canonical mapping historically includes bare CR characters *inside*
    # quoted description fields. Some R/platform CSV scanners interpret these
    # as physical record breaks and return a truncated table with warnings.
    # Normalise only an IN-MEMORY COPY; never rewrite or alter source hashes.
    if (identical(normalizePath(p, mustWork=TRUE),
                  normalizePath(mapping_csv, mustWork=TRUE))) {
      nbytes <- file.info(p)$size
      if (is.na(nbytes) || nbytes<=0 || nbytes>1e8)
        fail('Canonical mapping has implausible/unknown file size: ',p)
      # MD5 is validated BEFORE any text decoding. The current bytes
      # are also required by the accepted Script 05 v1.5 output; four source
      # descriptions and two ICTFEED contexts are explicitly checked below.
      mapping_hash <- md5(p)
      if (!identical(mapping_hash, expected_mapping_hash))
        fail('Controlled canonical mapping revision MD5 mismatch. Expected ',
             expected_mapping_hash,'; observed ',mapping_hash,
             '. Accepted Script 05 must use the identical mapping ',
             previous_script05_mapping_hash,
             '. Preserve the supplied file and review changes rather than ',
             'changing the expected checksum: ',p)
      bytes <- readBin(p, what='raw', n=as.integer(nbytes))
      if (length(bytes)!=nbytes) fail('Incomplete canonical mapping read: ',p)
      lone_cr <- sum(bytes==as.raw(13L)) -
        sum(head(bytes,-1L)==as.raw(13L) & tail(bytes,-1L)==as.raw(10L))
      txt <- rawToChar(bytes)
      Encoding(txt) <- 'UTF-8'
      r_utf8_verdict <- isTRUE(validUTF8(txt))
      if (!r_utf8_verdict)
        fail('Controlled mapping file is not valid UTF-8 although its MD5 was ',
             'reviewed. Do not bypass encoding checks: ',p)
      txt <- sub('^\ufeff', '', txt, useBytes=TRUE)
      txt <- gsub('\r\n', '\n', txt, fixed=TRUE, useBytes=TRUE)
      txt <- gsub('\r', ' ', txt, fixed=TRUE, useBytes=TRUE)
      z <- tryCatch(
        withCallingHandlers(utils::read.csv(text=txt,
                                            stringsAsFactors=FALSE, check.names=FALSE,
                                            na.strings=character(), fill=FALSE),
                            warning=function(w) stop('Mapping CSV parser warning: ',conditionMessage(w))),
        error=function(e) fail('Canonical mapping CSV could not be parsed safely: ',
                               conditionMessage(e),'. Check the repository CSV.'))
      if(nrow(z)!=1225L || ncol(z)!=42L)
        fail('Canonical mapping CSV unexpected shape after safe parsing: ',
             nrow(z),' rows / ',ncol(z),' columns; expected 1225 x 42. ',
             'Inspect repository file integrity; do not continue with truncated mapping.')
      if(anyDuplicated(z$renamed_variable) || any(!nzchar(trimws(z$renamed_variable))))
        fail('Canonical mapping keys are blank/duplicated after parsing.')
      message('Controlled canonical mapping revision parsed read-only: ',
              nrow(z),' rows / ',ncol(z),' columns; bare CR normalized ',
              'IN MEMORY: ',lone_cr,'; source MD5: ',mapping_hash,
              '; R validUTF8: ',r_utf8_verdict)
    } else {
      z <- tryCatch(utils::read.csv(p, stringsAsFactors=FALSE, check.names=FALSE,
                                    na.strings=character(), fileEncoding='UTF-8-BOM'),
                    error=function(e) fail('Cannot read metadata CSV [',p,']: ',
                                           conditionMessage(e)))
    }
    if (anyDuplicated(names(z))) fail('Duplicate CSV field names: ',p)
    z
  }
  require_cols <- function(x, n, label) {
    miss <- setdiff(n,names(x))
    if(length(miss)) fail(label,' missing columns: ',paste(miss,collapse=', '))
  }
  unique_key <- function(x,label) {
    if(any(blank(x)) || anyDuplicated(fmt(x))) fail(label,' has blank/duplicate keys.')
  }
  safe_pct <- function(x,n) if(n>0L) 100*x/n else NA_real_
  elapsed_now <- format(Sys.time(),'%Y-%m-%d %H:%M:%S %Z')
  if (min_scenario_schools_for_review < 30L ||
      minimum_school_category_n_for_review < 2L ||
      min_scenario_unweighted_retention<=0 || min_scenario_unweighted_retention>1)
    fail('Invalid review thresholds.')
  
  # ---- 1. Mandatory verified source evidence -----------------------------
  paths <- c(v2_dataset=data_v2_rds,v21_dataset=data_v21_rds,
             inventory=inventory_csv,canonical_mapping=mapping_csv,
             missingness_decisions=missingness_csv,
             candidate_decisions=candidate_decisions_csv,
             pair_decisions=pair_decisions_csv,
             dataset_version_register=version_register_csv)
  hashes_before <- vapply(paths,md5,character(1))
  if (hashes_before[['v2_dataset']]!=expected_v2_hash ||
      hashes_before[['v21_dataset']]!=expected_v21_hash)
    fail('v2/v2.1 RDS hash differs from independently verified Script 05c chain. ',
         'Do not silently substitute a different dataset or bypass versioning.')
  
  register <- csv_in(version_register_csv)
  require_cols(register,c('dataset_version','dataset_path','md5',
                          'parent_version','parent_md5','status',
                          'independent_pairwise_comparison'), 'dataset-version register')
  unique_key(register$dataset_version,'dataset-version register')
  i2 <- match('v2',register$dataset_version)
  i21 <- match('v2_1',register$dataset_version)
  if (anyNA(c(i2,i21))) fail('Dataset-version register requires v2 and v2_1 records.')
  # The registry records independent verification in its own PASS field.
  # The status denotes researcher's adoption of the verified v2.1 input,
  # and is not required to contain the literal word 'VERIFIED'.
  if (fmt(register$md5[i2])!=expected_v2_hash ||
      fmt(register$md5[i21])!=expected_v21_hash ||
      fmt(register$parent_md5[i21])!=expected_v2_hash ||
      fmt(register$parent_version[i21])!='v2' ||
      !grepl('PASS',fmt(register$independent_pairwise_comparison[i21]),fixed=TRUE) ||
      !identical(fmt(register$status[i21]),
                 'ADOPTED_PRIMARY_INFERENTIAL_MODELLING_INPUT_2026_11_13'))
    fail('Version-register provenance does not support verified v2 -> v2.1 adoption.')
  
  old <- readRDS(data_v2_rds)
  dat <- readRDS(data_v21_rds)
  if (!is.data.frame(old) || !is.data.frame(dat) ||
      nrow(dat)!=expected_n_students || nrow(old)!=expected_n_students ||
      ncol(dat)!=1099L || !identical(names(old),names(dat)) ||
      !identical(dim(old),dim(dat)))
    fail('Unexpected dataset shape/columns or changed version dimensions.')
  for (k in c('student_id','school_id','scdv_internet_connected_computers'))
    if (!k %in% names(dat)) fail('Dataset missing essential variable: ', k)
  if (anyDuplicated(toupper(names(dat)))) fail('Case-insensitive duplicate dataset columns.')
  sid <- fmt(dat$student_id)
  sch <- fmt(dat$school_id)
  if (any(blank(sid)) || anyDuplicated(sid) || any(blank(sch)) ||
      length(unique(sch))!=expected_n_schools ||
      !identical(dat$student_id,old$student_id) ||
      !identical(dat$school_id,old$school_id))
    fail('Student/school IDs, nesting, or expected school count invalid.')
  schools <- unique(sch)
  school_rows <- match(schools,sch)
  school_data <- dat[school_rows,,drop=FALSE]
  
  unchanged_nonrat <- NA_integer_
  if(isTRUE(verify_v2_to_v21_columns)) {
    all_other <- setdiff(names(dat),'scdv_internet_connected_computers')
    same <- vapply(all_other,function(v) identical(old[[v]],dat[[v]]),logical(1))
    unchanged_nonrat <- sum(same)
    if(!all(same) || !identical(attributes(old),attributes(dat)))
      fail('Unexpected change outside RATCMP2 or change in data-frame attributes: ',
           paste(head(all_other[!same],12L),collapse=', '))
  }
  a <- old[['scdv_internet_connected_computers']]
  b <- dat[['scdv_internet_connected_computers']]
  is_change <- (is.na(a)!=is.na(b)) |
    (!is.na(a) & !is.na(b) & (as.character(a)!=as.character(b)))
  change_schools <- unique(sch[is_change])
  n_schools_nonmissing <- function(v) sum(!is.na(v[school_rows]))
  if(sum(is_change)!=56L || length(change_schools)!=7L ||
     any(!is.na(a[is_change])) || any(is.na(b[is_change])) ||
     n_schools_nonmissing(a)!=263L || n_schools_nonmissing(b)!=270L ||
     !identical(attributes(a),attributes(b)))
    fail('v2 -> v2.1 differs from the seven-school, 56-row RATCMP2 correction.')
  changed_sch_values <- b[match(change_schools,sch)]
  if (!is.numeric(changed_sch_values) ||
      sum(changed_sch_values==1)!=6L || sum(changed_sch_values==0)!=1L)
    fail('Reconstructed RATCMP2 values are not six 1s and one 0.')
  rm(old)
  
  # ---- 2. Exact PISA design infrastructure, NO modelling yet -------------
  colupper <- toupper(names(dat))
  source_var <- function(name) {
    j <- match(toupper(name),colupper)
    if(is.na(j)) fail('Missing design variable: ', name)
    names(dat)[j]
  }
  pv_by_domain <- setNames(lapply(c('MATH','READ','SCIE'), function(o)
    vapply(paste0('PV',1:10,o),source_var,character(1))),
    c('MATH','READ','SCIE'))
  weight <- source_var('W_FSTUWT')
  replicates <- vapply(paste0('W_FSTURWT',1:80),source_var,character(1))
  weights <- dat[[weight]]
  if (!is.numeric(weights) || any(!is.finite(weights)) || any(weights<=0))
    fail('Final student weight invalid: positive finite weight required.')
  rep_valid <- vapply(replicates,function(nm) {
    x <- dat[[nm]]
    is.numeric(x) && all(is.finite(x)) && all(x>=0) && sum(x)>0
  },logical(1))
  if(!all(rep_valid)) fail('Invalid BRR replicate weight(s): ',
                           paste(replicates[!rep_valid],collapse=', '))
  pv_valid <- vapply(unlist(pv_by_domain,use.names=FALSE),function(nm) {
    x <- dat[[nm]]; is.numeric(x) && all(is.finite(x))
  },logical(1))
  if(!all(pv_valid)) fail('Missing/nonfinite plausible values: ',
                          paste(names(pv_valid)[!pv_valid],collapse=', '))
  all_pv <- unlist(pv_by_domain,use.names=FALSE)
  
  # ---- 3. Canonical inventory, decisions and provenance ------------------
  inv <- csv_in(inventory_csv)
  decisions <- csv_in(candidate_decisions_csv)
  pair <- csv_in(pair_decisions_csv)
  missingness <- csv_in(missingness_csv)
  mapping <- csv_in(mapping_csv)
  require_cols(inv,c('cleaned_variable','original_pisa_code',
                     'approved_working_primary_block','measurement_level'),
               'approved 274-candidate inventory')
  require_cols(decisions,c('cleaned_variable','original_pisa_code',
                           'working_block','available_in_stage2',
                           'reviewer_decision','analytical_role','rationale'),
               'researcher candidate decisions')
  require_cols(pair,c('var_a','var_b','pair_decision','pair_rationale',
                      'pearson_r_unweighted_screen','n_joint_units'),
               'current pair decisions')
  require_cols(missingness,c('cleaned_variable','researcher_decision','required_follow_up'),
               'Script 02 missingness decisions')
  require_cols(mapping,c('renamed_variable','original_variable_name',
                         'derived_variable_calculation'), 'canonical mapping')
  # Sanity-check exact candidate-variable names and original PISA codes,
  # including the six researcher-derived '_self' composites, after import.
  idx_map <- match(inv$cleaned_variable, mapping$renamed_variable)
  if (anyNA(idx_map) || any(fmt(inv$original_pisa_code) !=
                            fmt(mapping$original_variable_name[idx_map])))
    fail('Canonical mapping import does not match 274 approved candidate ',
         'names and original PISA codes. Stop; do not repair metadata silently.')
  for (ob in list(inv=inv,decisions=decisions,missingness=missingness))
    unique_key(ob$cleaned_variable,'candidate/missingness register')
  if(nrow(inv)!=274L || nrow(decisions)!=274L || nrow(pair)!=12L ||
     !setequal(inv$cleaned_variable,decisions$cleaned_variable))
    fail('Unexpected candidate inventory / pair-decision record counts or keys.')
  di <- match(inv$cleaned_variable,decisions$cleaned_variable)
  if(anyNA(di) || any(fmt(inv$original_pisa_code)!=fmt(decisions$original_pisa_code[di])) ||
     any(fmt(inv$approved_working_primary_block)!=fmt(decisions$working_block[di])))
    fail('Candidate register original codes or seven-block assignments differ from inventory.')
  candidate_names <- inv$cleaned_variable
  absent <- setdiff(candidate_names,names(dat))
  if(!identical(absent,'stdv_perseverance_agreement_self'))
    fail('Historical candidate availability unexpectedly changed: ',paste(absent,collapse=', '))
  if(sum(fmt(decisions$reviewer_decision)=='hold_pending_review')!=21L ||
     sum(fmt(decisions$reviewer_decision)=='secondary_or_sensitivity')!=14L ||
     sum(blank(decisions$reviewer_decision))!=239L)
    fail('Candidate decision-classification counts changed; researcher revalidation required.')
  if(any(fmt(decisions$reviewer_decision[di])=='primary_candidate'))
    fail('Premature primary_candidate labels; Script 06 only reviews provisional roles.')
  if (any(fmt(decisions$reviewer_decision[di[match(absent,candidate_names)]]) != 'hold_pending_review'))
    fail('Unavailable ST307 is not held in authoritative register.')
  valid_pair <- c('retain_both_distinct_constructs',
                  'retain_both_different_specifications',
                  'prefer_var_a_pending_model_check',
                  'prefer_var_b_pending_model_check',
                  'hold_pair_for_further_review')
  key_pair <- function(a,b) paste(pmin(fmt(a),fmt(b)),pmax(fmt(a),fmt(b)),sep=' || ')
  unique_key(key_pair(pair$var_a,pair$var_b),'approved pair register')
  if(any(fmt(pair$var_a)>=fmt(pair$var_b)) ||
     any(!pair$var_a %in% candidate_names) || any(!pair$var_b %in% candidate_names) ||
     any(!fmt(pair$pair_decision) %in% valid_pair) || any(blank(pair$pair_rationale)))
    fail('Unapproved/invalid pair-decision content.')
  seven_block_n <- length(unique(inv$approved_working_primary_block))
  if(seven_block_n!=7L) fail('Expected seven approved working blocks.')
  
  # The latest PASS Script 05 descriptive screen refers to v2 and may predate
  # the subsequent metadata decisions: read it as verified EVIDENCE, not a
  # replacement for the current authoritative candidate/pair registers.
  accepted05 <- NULL
  if(dir.exists(script05_root)) {
    available_runs <- list.dirs(script05_root,recursive=FALSE,full.names=TRUE)
    available_runs <- available_runs[grepl('^run_',basename(available_runs))]
    available_runs <- available_runs[order(basename(available_runs),decreasing=TRUE)]
    for(d in available_runs) {
      needed <- c('13_SCRIPT05_INTEGRITY_CHECKS.csv',
                  '14_READ_ONLY_SOURCE_CHECKSUM_MANIFEST_FINAL.csv',
                  '04_EXACT_NUMERIC_CORRELATION_PAIRS_UNWEIGHTED_SCREEN.csv',
                  '15_SCRIPT05_READINESS_FOR_SCRIPT06_REVIEW.csv',
                  '03_FULL_274_CANDIDATE_MEASUREMENT_REVIEW_NOT_SELECTED.csv',
                  '17c_NEW_NUMERIC_95_97_98_99_HIGH_CORRELATION_PAIRS_UNAPPROVED.csv',
                  '17d_NUMERIC_95_97_98_99_SUPPLEMENT_READINESS_AND_REVIEW_GATE.csv')
      if(!all(file.exists(file.path(d,needed)))) next
      ck <- tryCatch(csv_in(file.path(d,needed[1])),error=function(e) NULL)
      mf <- tryCatch(csv_in(file.path(d,needed[2])),error=function(e) NULL)
      pp <- tryCatch(csv_in(file.path(d,needed[3])),error=function(e) NULL)
      rd <- tryCatch(csv_in(file.path(d,needed[4])),error=function(e) NULL)
      evid <- tryCatch(csv_in(file.path(d,needed[5])),error=function(e) NULL)
      new05 <- tryCatch(csv_in(file.path(d,needed[6])),error=function(e) NULL)
      supplement05 <- tryCatch(csv_in(file.path(d,needed[7])),error=function(e) NULL)
      if(is.null(ck)||is.null(mf)||is.null(pp)||is.null(rd)||is.null(evid)||
         is.null(new05)||is.null(supplement05)) next
      if(!all(c('status','check') %in% names(ck)) ||
         !all(c('role','md5_at_end','unchanged') %in% names(mf)) ||
         !all(c('var_a','var_b') %in% names(pp)) ||
         !all(c('n_historical_candidates','n_numeric_high_correlation_pairs') %in% names(rd))) next
      # Forward-only provenance: require Script 05 v1.5 on the SAME v2
      # data, current 1,225-row mapping, candidate inventory and decisions.
      # A successful older Script 05 v1.1 archive is not sufficient here.
      role05 <- c('dataset','candidate_inventory','canonical_mapping',
                  'decision_register')
      z <- match(role05,mf$role)
      need05 <- c(expected_v2_hash,hashes_before[['inventory']],
                  expected_mapping_hash,hashes_before[['missingness_decisions']])
      if(anyNA(z) ||
         !identical(fmt(mf$md5_at_end[z]),unname(fmt(need05))) ||
         !all(flag(mf$unchanged[z]))) next
      if(!all(c('v1_5_supplement_extra_numeric_95_97_98_99',
                'v1_5_supplement_new_unapproved_pairs') %in% names(rd))) next
      if(!all(c('extra_numeric_95_97_98_99_variables',
                'new_high_correlation_pairs') %in% names(supplement05))) next
      if(nrow(supplement05)!=1L ||
         supplement05$extra_numeric_95_97_98_99_variables[1L]!=14L ||
         supplement05$new_high_correlation_pairs[1L]!=2L ||
         rd$v1_5_supplement_extra_numeric_95_97_98_99[1L]!=14L ||
         rd$v1_5_supplement_new_unapproved_pairs[1L]!=2L) next
      if(nrow(new05)!=2L || !all(c('var_a','var_b','measurement_level',
                                   'pearson_r_unweighted_screen','n_joint_units',
                                   'manual_disposition') %in% names(new05))) next
      expected_new05 <- key_pair(
        c('sc_parents_initiative_behavior','sc_teachers_initiative_behavior'),
        c('sc_parents_initiative_progress','sc_teachers_initiative_progress'))
      if(!setequal(key_pair(new05$var_a,new05$var_b),expected_new05) ||
         any(fmt(new05$measurement_level)!='School level') ||
         any(as.integer(new05$n_joint_units)!=279L) ||
         any(abs(as.numeric(new05$pearson_r_unweighted_screen))<0.8) ||
         any(fmt(new05$manual_disposition)!='NOT_REVIEWED_NOT_APPROVED')) next
      if(any(toupper(fmt(ck$status))!='PASS') || nrow(pp)!=12L ||
         nrow(rd)!=1L || rd$n_historical_candidates[1]!=274L ||
         rd$n_numeric_high_correlation_pairs[1]!=12L) next
      if(!setequal(key_pair(pp$var_a,pp$var_b),key_pair(pair$var_a,pair$var_b))) next
      if(nrow(evid)!=274L || !'cleaned_variable' %in% names(evid) ||
         !setequal(evid$cleaned_variable,candidate_names)) next
      accepted05 <- list(directory=d,checks=ck,manifest=mf,pairs=pp,
                         readiness=rd,evidence=evid,supplementary_pairs=new05,
                         supplementary_summary=supplement05)
      break
    }
  }
  if (is.null(accepted05) && require_accepted_script05_archive)
    fail('No verified Script 05 v1.5 output matches v2, the CURRENT mapping, ',
         'all candidate/decision input hashes, the original 12 approved pairs and ',
         'the 14-variable/2-pair supplementary screen. Run the accepted forward-only ',
         'Script 05 first; do not bypass provenance.')
  if (is.null(accepted05) && require_approved_pair_decisions)
    fail('Approved pair decisions cannot be anchored to verified Script 05 screening.')
  
  if(!is.null(accepted05)) {
    ii <- match(key_pair(pair$var_a,pair$var_b),
                key_pair(accepted05$pairs$var_a,accepted05$pairs$var_b))
    for(nm in c('pearson_r_unweighted_screen','n_joint_units')) {
      if(!nm %in% names(accepted05$pairs))
        fail('Archived Script 05 pairs missing field: ',nm)
    }
    old_r <- suppressWarnings(as.numeric(accepted05$pairs$pearson_r_unweighted_screen[ii]))
    new_r <- suppressWarnings(as.numeric(pair$pearson_r_unweighted_screen))
    if(anyNA(old_r) || anyNA(new_r) || any(abs(old_r-new_r)>1e-8) ||
       any(as.integer(accepted05$pairs$n_joint_units[ii])!=as.integer(pair$n_joint_units)))
      fail('Approved pair correlation values/n are not identical to verified v2 screening.')
  }
  
  # ---- 4. Unique output directory after validating all required sources ---
  dir.create(output_root,recursive=TRUE,showWarnings=FALSE)
  stamp <- format(Sys.time(),'%Y%m%d_%H%M%S')
  out <- file.path(output_root,paste0('run_',stamp,'_pid',Sys.getpid()))
  if(dir.exists(out)) fail('Output directory already exists: ',out)
  if(!dir.create(out,recursive=FALSE,showWarnings=FALSE))
    fail('Unable to create unique Script 06 output run.')
  written <- character()
  write_csv <- function(obj,nm) {
    target <- file.path(out,nm)
    if(file.exists(target)) fail('Refusing to overwrite output: ',target)
    utils::write.csv(obj,target,row.names=FALSE,na='',fileEncoding='UTF-8')
    written <<- c(written,nm)
  }
  write_rds <- function(obj,nm) {
    target <- file.path(out,nm)
    if(file.exists(target)) fail('Refusing to overwrite output: ',target)
    saveRDS(obj,target)
    written <<- c(written,nm)
  }
  
  # ---- 5. Pre-specified researcher-review scenarios (NOT FINAL MODELS) ----
  # Scenarios are deliberately THEORY-LED, not RF-rank or p-value selected.
  # The seven-block register is authoritative for roles; scenario definitions
  # make the candidate combinations transparent for researcher review.
  B <- c('stdv_escs_index','st_student_gender','stdv_student_age')
  S <- c(B,'scdv_school_size')
  in_school <- c('icdv_ict_access_quality','icdv_ict_use_subject_lessons',
                 'sc_num_data_projectors','scdv_digital_learning_preparedness')
  out_school <- c('stdv_ict_resources','icdv_ict_outside_class_self',
                  'st_digital_learning_weekend_hours','st_digital_leisure_weekend_hours')
  cross_context <- c('icdv_ict_online_practices','icdv_ict_self_efficacy')
  C <- c(S,'stdv_ict_resources','icdv_ict_access_quality',
         'icdv_ict_use_subject_lessons','icdv_ict_outside_class_self',
         'icdv_ict_online_practices','icdv_ict_self_efficacy',
         'sc_num_data_projectors','scdv_digital_learning_preparedness')
  proposed <- list(
    B0_student_background = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=B,
                                 purpose='Minimal theory-led student-level context, not a final confounder set'),
    B1_background_school_scale = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=S,
                                      purpose='Adds school size to baseline; evaluate school/sample loss'),
    I1_in_school_core = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(S,in_school),
                             purpose='In-school ICT access quality, subject-lesson use, infrastructure and school readiness'),
    I2_in_school_plus_feedback = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(S,in_school,'icdv_ict_support_feedback_self'),
                                      purpose='ICTFEED is cross-context: lessons or homework, NOT exclusively in-school'),
    O1_out_of_school_core = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(S,out_school),
                                 purpose='Home resources, outside-class school-related ICT activities, weekend learning/leisure'),
    O2_out_of_school_plus_information = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(S,out_school,'icdv_ict_online_practices'),
                                             purpose='Online information practices are cross-context, not necessarily home-only'),
    C1_combined_ict_core = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=C,
                                purpose='Parsimonious combined student/school ICT constructs; all PV domains'),
    C2_combined_plus_feedback = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(C,'icdv_ict_support_feedback_self'),
                                     purpose='Sensitivity to adding cross-context ICT-supported feedback/practice'),
    L1_combined_plus_dispositions = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(C,'stdv_curiosity_agreement','stdv_emotional_control_agreement'),
                                         purpose='Learner-disposition adjustment, NOT causal mediation'),
    L2_combined_plus_instruction = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(C,'stdv_curiosity_agreement','stdv_emotional_control_agreement',
                                                                                                                 'stdv_student_teacher_relation','st_total_class_periods_per_week'),
                                        purpose='Expanded instructional/relational context; do not treat all as baseline confounders'),
    M1_math_exposure_reasoning = list(domain='MATH',family='survey_design_review',variables=c(C,'stdv_exposure_formal_applied_math','stdv_cognitive_activation_reasoning'),
                                      purpose='Mathematics subject-specific exposure and reasoning extension'),
    M2_math_school_staffing = list(domain='MATH',family='survey_design_review',variables=c(C,'stdv_exposure_formal_applied_math','stdv_cognitive_activation_reasoning',
                                                                                           'scdv_total_math_teachers','scdv_math_extra_activities'),
                                   purpose='Mathematics school staffing/activities extension; check dependence on school size'),
    K1_school_soc_context = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(C,'sc_disadvantaged_homes'),
                                 purpose='Principal-reported disadvantaged-school composition, not school-mean ESCS'),
    K2_school_resource_context = list(domain=c('MATH','READ','SCIE'),family='survey_design_review',variables=c(C,'scdv_material_shortage','scdv_student_school_climate_factors'),
                                      purpose='Additional school resource/climate constraints, not a causal explanation'),
    A1_grade_instead_of_age = list(domain=c('MATH','READ','SCIE'),family='sensitivity_review',variables=c('stdv_escs_index','st_student_gender','st_student_grade_level','scdv_school_size'),
                                   purpose='GRADE and ST001D01T proven equivalent in Thailand; use absolute grade, not both'),
    A2_school_availability_instead_of_quality = list(domain=c('MATH','READ','SCIE'),family='sensitivity_review',variables=c(S,'icdv_ict_at_school','icdv_ict_use_subject_lessons',
                                                                                                                            'sc_num_data_projectors','scdv_digital_learning_preparedness'),
                                                     purpose='Availability-versus-quality construct contrast, NOT exact substitutes'),
    A3_home_ict_availability = list(domain=c('MATH','READ','SCIE'),family='sensitivity_review',variables=c(S,'icdv_ict_at_home','icdv_ict_outside_class_self',
                                                                                                           'st_digital_learning_weekend_hours','st_digital_leisure_weekend_hours'),
                                    purpose='Home device availability versus broad ICTRES construct comparison'),
    A4_rATCMP2_reconstruction = list(domain=c('MATH','READ','SCIE'),family='sensitivity_review',variables=c(S,'icdv_ict_access_quality','icdv_ict_use_subject_lessons',
                                                                                                            'scdv_internet_connected_computers'),
                                     purpose='RATCMP2 v2.1 school ratio; compare v2/v2.1 sample size; 0/0=0 convention'),
    A5_school_computer_availability = list(domain=c('MATH','READ','SCIE'),family='sensitivity_review',variables=c(S,'icdv_ict_access_quality','icdv_ict_use_subject_lessons',
                                                                                                                  'scdv_computer_availability'),
                                           purpose='RATCMP1 alternative school-equipment density construct'),
    H1_hlm_student_and_school_scale = list(domain=c('MATH','READ','SCIE'),family='HLM_feasibility_only',variables=S,
                                           purpose='Students nested in schools; not a fitted HLM or design-based replacement'),
    H2_hlm_school_ict_context = list(domain=c('MATH','READ','SCIE'),family='HLM_feasibility_only',variables=c(C,'sc_disadvantaged_homes'),
                                     purpose='School ICT and composition; school-mean ESCS is an UNAPPROVED derived contextual candidate')
  )
  # New Script 05 correlations are REVIEW-ONLY and may not silently
  # modify the approved 12-pair register or provisional scenario definitions.
  if(!is.null(accepted05)) {
    np <- accepted05$supplementary_pairs
    joint <- lapply(seq_len(nrow(np)),function(i) {
      where <- names(proposed)[vapply(proposed,function(z)
        all(c(np$var_a[i],np$var_b[i]) %in% z$variables),logical(1))]
      data.frame(var_a=np$var_a[i],var_b=np$var_b[i],
                 measurement_level=np$measurement_level[i],
                 pearson_r_unweighted_screen=np$pearson_r_unweighted_screen[i],
                 n_joint_units=np$n_joint_units[i],
                 n_provisional_scenarios_joint=length(where),
                 joint_scenario_names=paste(where,collapse='; '),
                 approved_pair_registry_membership=FALSE,
                 disposition='UNAPPROVED_DESCRIPTIVE_FLAG_NOT_USED_TO_SELECT_MODELS',
                 stringsAsFactors=FALSE)
    })
    supplement_handoff <- do.call(rbind,joint)
    write_csv(supplement_handoff,
              '06e_SCRIPT05_SUPPLEMENTARY_PAIR_MODEL_SCENARIO_CROSSWALK.csv')
    if(any(supplement_handoff$n_provisional_scenarios_joint>0L))
      fail('Unreviewed Script 05 supplementary pair occurs jointly in ',
           'provisional Script 06 scenario: review 06e before proceeding.')
  }
  spec_vars <- unique(unlist(lapply(proposed,function(z) z$variables),use.names=FALSE))
  untracked <- setdiff(spec_vars,candidate_names)
  if(length(untracked)) fail('Scenario contains variable outside 274 inventory: ',paste(untracked,collapse=', '))
  unavailable <- setdiff(spec_vars,names(dat))
  if(length(unavailable)) fail('Scenario contains unavailable held predictor: ',paste(unavailable,collapse=', '))
  q <- match(spec_vars,decisions$cleaned_variable)
  held_in_spec <- spec_vars[decisions$reviewer_decision[q] %in%
                              c('hold_pending_review','exclude_with_rationale',
                                'not_selected_for_current_specification')]
  if(length(held_in_spec)) fail('Held/excluded variable in review scenarios: ',paste(held_in_spec,collapse=', '))
  # Assert that the key agreed provisional roles, rather than incidental RF
  # ranking, are documented in current metadata.
  core_expected <- c(B,'scdv_school_size')
  r <- match(core_expected,decisions$cleaned_variable)
  if(any(fmt(decisions$analytical_role[r])!='provisional_core_adjustment_not_model_selected'))
    fail('Seven-block candidate register is missing one or more approved core-role annotations.')
  key_ict <- c(in_school,out_school,cross_context,'icdv_ict_support_feedback_self')
  if (any(blank(decisions$analytical_role[match(key_ict,decisions$cleaned_variable)])))
    fail('Candidate register lacks approved provisional ICT role annotations.')
  
  # ---- 6. Source-aware preliminary checks and non-NA conventions ---------
  # Separate original nonresponse and questionnaire non-administration from
  # genuinely usable predictor values. Keep 'Not applicable' substantively
  # available where it is an explicit, legitimate response category (e.g.,
  # ST322); a later researcher decision must approve the categorical coding.
  # NEVER recode or impute the source vectors.
  special_strings <- c('valid_skip','random_skip','not applicable',
                       'no response','nonresponse','missing','invalid','refused',
                       'not_applicable','valid skip','random skip')
  unavailable_labelled <- c('valid_skip','valid skip','random_skip',
                            'random skip','no response','nonresponse','missing','invalid',
                            'refused','system missing','system_missing','not reached',
                            'not administered','not_administrated')
  reason_for_unavailability <- function(x) {
    out <- rep('observed',length(x))
    out[is.na(x)] <- 'system_NA'
    if(is.numeric(x)) {
      out[!is.na(x) & !is.finite(x)] <- 'nonfinite_numeric'
    } else if(is.factor(x)||is.character(x)) {
      y <- tolower(trimws(as.character(x)))
      out[!is.na(y) & !nzchar(y)] <- 'blank_string'
      out[!is.na(y) & y %in% c('valid_skip','valid skip')] <- 'valid_skip'
      out[!is.na(y) & y %in% c('random_skip','random skip')] <- 'random_skip'
      other_labelled <- setdiff(unavailable_labelled,
                                c('valid_skip','valid skip','random_skip','random skip'))
      out[!is.na(y) & y %in% other_labelled] <- 'labelled_nonresponse'
    }
    out
  }
  observed_mask <- function(x) reason_for_unavailability(x)=='observed'
  special_count <- function(x) {
    if(!(is.factor(x)||is.character(x))) return(0L)
    y <- tolower(trimws(as.character(x)))
    sum(!is.na(y) & y %in% special_strings)
  }
  not_applicable_count <- function(x) {
    if(!(is.factor(x)||is.character(x))) return(0L)
    y <- tolower(trimws(as.character(x)))
    sum(!is.na(y) & y %in% c('not applicable','not_applicable'))
  }
  sum_weights <- sum(weights)
  class_note <- function(x) paste(class(x),collapse=';')
  variable_inventory <- do.call(rbind,lapply(candidate_names,function(v) {
    j <- match(v,decisions$cleaned_variable)
    present <- v %in% names(dat)
    x <- if(present) dat[[v]] else NULL
    schools_variable <- grepl('^School',fmt(inv$measurement_level[match(v,inv$cleaned_variable)]),ignore.case=TRUE)
    if(present) {
      sample_x <- if(schools_variable) x[school_rows] else x
      ok <- observed_mask(sample_x)
      n_units <- length(sample_x)
      n_missing <- sum(!ok)
      n_system_or_nonfinite <- sum(reason_for_unavailability(sample_x) %in%
                                     c('system_NA','nonfinite_numeric'))
      n_skip <- sum(reason_for_unavailability(sample_x) %in%
                      c('valid_skip','random_skip'))
      n_nonresponse <- sum(reason_for_unavailability(sample_x) %in%
                             c('blank_string','labelled_nonresponse'))
      n_unique <- length(unique(as.character(sample_x[ok])))
      n_special <- special_count(sample_x)
    } else {
      n_units <- if(schools_variable) length(schools) else nrow(dat)
      n_missing <- n_units; n_unique <- 0L; n_special <- 0L
      n_system_or_nonfinite <- n_units; n_skip <- 0L; n_nonresponse <- 0L
    }
    ev <- if(!is.null(accepted05))
      accepted05$evidence[match(v,accepted05$evidence$cleaned_variable),,drop=FALSE]
    else NULL
    ev_num <- function(nm) if(!is.null(ev) && nm %in% names(ev))
      suppressWarnings(as.numeric(ev[[nm]][1])) else NA_real_
    ev_text <- function(nm) if(!is.null(ev) && nm %in% names(ev))
      fmt(ev[[nm]][1]) else ''
    data.frame(variable=v, original_pisa_code=fmt(decisions$original_pisa_code[j]),
               working_block=fmt(decisions$working_block[j]),
               level=fmt(inv$measurement_level[match(v,inv$cleaned_variable)]),
               reviewer_decision=fmt(decisions$reviewer_decision[j]),
               analytical_role=fmt(decisions$analytical_role[j]),
               measurement_caveat=fmt(decisions$special_measurement_caveat[j]),
               available=present, n_units=n_units,
               n_usable_for_provisional_model=n_units-n_missing,
               n_unavailable_for_provisional_model=n_missing,
               n_system_or_nonfinite=n_system_or_nonfinite,
               n_valid_or_random_skips=n_skip,
               n_blank_or_labelled_nonresponse=n_nonresponse,
               n_distinct_usable_values=n_unique,
               n_text_skip_or_not_applicable=n_special,
               n_substantive_not_applicable=if(present) not_applicable_count(sample_x) else 0L,
               pct_unavailable_for_provisional_model=safe_pct(n_missing,n_units),
               class=if(present) class_note(x) else 'ABSENT',
               chosen_in_n_scenarios=sum(vapply(proposed,function(z) v %in% z$variables,logical(1))),
               historical_RF_topk_recurrence=ev_num('historical_rf_n_topk_slices'),
               historical_RF_best_rank=ev_num('historical_rf_best_rank_any'),
               historical_RF_n_outcomes_topk=ev_num('historical_rf_n_outcomes_topk'),
               historical_RF_n_framework_groups_topk=ev_num('historical_rf_n_framework_groups_topk'),
               historical_RF_small_slice_qualifier=ev_text('RF_small_slice_support_QUALIFIER'),
               RF_provenance='HISTORICAL_SCREENING_NOT_DESIGN_BASED_INFERENCE',
               stringsAsFactors=FALSE)
  }))
  write_csv(variable_inventory,'01_FULL_274_CANDIDATE_ROLE_AND_MEASUREMENT_SNAPSHOT.csv')
  
  scenarios_meta <- do.call(rbind,lapply(names(proposed),function(sid_name) {
    z <- proposed[[sid_name]]
    v <- unique(z$variables)
    if(length(v)!=length(z$variables)) fail('Duplicate predictor within scenario ',sid_name)
    data.frame(scenario=sid_name,domain=paste(z$domain,collapse=';'),
               family=z$family,n_source_predictors=length(v),
               n_school_level_predictors=sum(grepl('^(sc_|scdv_)',v)),
               n_student_level_predictors=sum(!grepl('^(sc_|scdv_)',v)),
               scenario_rationale=z$purpose,selection_status='PROVISIONAL_NOT_FINAL',
               stringsAsFactors=FALSE)
  }))
  member <- do.call(rbind,lapply(names(proposed),function(id) {
    vs <- proposed[[id]]$variables
    ii <- match(vs,decisions$cleaned_variable)
    data.frame(scenario=id,domain=paste(proposed[[id]]$domain,collapse=';'),
               family=proposed[[id]]$family,
               term_order=seq_along(vs),variable=vs,
               working_block=decisions$working_block[ii],
               provisional_role=decisions$analytical_role[ii],
               historical_RF_topk_recurrence=variable_inventory$historical_RF_topk_recurrence[
                 match(vs,variable_inventory$variable)],
               historical_RF_n_outcomes_topk=variable_inventory$historical_RF_n_outcomes_topk[
                 match(vs,variable_inventory$variable)],
               reviewer_decision=decisions$reviewer_decision[ii],
               level=ifelse(grepl('^(sc_|scdv_)',vs),'school','student'),
               stringsAsFactors=FALSE)
  }))
  write_csv(scenarios_meta,'02_PROVISIONAL_MODEL_SCENARIO_CATALOGUE.csv')
  write_csv(member,'02b_MODEL_SCENARIO_MEMBERSHIP_AND_RESEARCHER_ROLES.csv')
  
  # ---- 7. Model-specific joint availability; NO PV means / score fits ----
  # For each candidate formula, complete cases require the selected predictor
  # set AND all 10 PVs of a domain. This is a planning diagnostic, NOT an
  # instruction to silently use listwise deletion in final regression.
  sample_rows <- list(); pervar_rows <- list(); size_rows <- list()
  masked <- list()
  cluster_sizes <- as.integer(table(sch))
  for (sn in names(proposed)) {
    v <- proposed[[sn]]$variables
    each <- lapply(v,function(nm) observed_mask(dat[[nm]]))
    mask_predictor <- Reduce(`&`,each)
    # Missingness is treated as provisional model availability without
    # changing the underlying data: random_skip and valid_skip denote
    # non-administered items; Not applicable remains a distinct category.
    # Future model formulae require explicit approval of any such categories.
    missing_by_var <- vapply(each,function(z) sum(!z),integer(1))
    pervar_rows[[sn]] <- data.frame(scenario=sn,variable=v,
                                    n_unavailable_for_provisional_model=missing_by_var,
                                    n_system_NA_or_nonfinite=vapply(v,function(nm)
                                      sum(reason_for_unavailability(dat[[nm]]) %in%
                                            c('system_NA','nonfinite_numeric')),integer(1)),
                                    n_valid_skip=vapply(v,function(nm)
                                      sum(reason_for_unavailability(dat[[nm]])=='valid_skip'),integer(1)),
                                    n_random_skip=vapply(v,function(nm)
                                      sum(reason_for_unavailability(dat[[nm]])=='random_skip'),integer(1)),
                                    n_labelled_nonresponse_or_blank=vapply(v,function(nm)
                                      sum(reason_for_unavailability(dat[[nm]]) %in%
                                            c('labelled_nonresponse','blank_string')),integer(1)),
                                    n_not_applicable_retained_as_category=vapply(v,function(nm)
                                      not_applicable_count(dat[[nm]]),integer(1)),
                                    n_special_text_categories=vapply(v,function(nm) special_count(dat[[nm]]),integer(1)),
                                    stringsAsFactors=FALSE)
    for (dom in proposed[[sn]]$domain) {
      pv_mask <- Reduce(`&`,lapply(pv_by_domain[[dom]],function(nm) observed_mask(dat[[nm]])))
      mask <- mask_predictor & pv_mask & observed_mask(weights)
      sc <- unique(sch[mask]); n_sc <- length(sc)
      n <- sum(mask)
      w_ret <- sum(weights[mask]) / sum_weights
      weighted_ess_students <- if(n>0) sum(weights[mask])^2 / sum(weights[mask]^2) else NA_real_
      # Not official PISA effective sample size; only a concentration heuristic.
      sizes <- as.integer(table(factor(sch[mask],levels=schools)))
      sizes_nonzero <- sizes[sizes>0L]
      school_weight_totals <- vapply(schools,function(scid) sum(weights[mask & sch==scid]),numeric(1))
      active_sums <- school_weight_totals[school_weight_totals>0]
      school_weight_concentration <- if(length(active_sums)>0L)
        sum(active_sums)^2/sum(active_sums^2) else NA_real_
      sample_rows[[paste(sn,dom,sep='__')]] <- data.frame(
        scenario=sn,outcome=dom,family=proposed[[sn]]$family,
        n_students_total=nrow(dat),n_eligible_students=n,
        n_excluded_students=nrow(dat)-n,
        unweighted_retention_pct=safe_pct(n,nrow(dat)),
        final_weight_mass_retained_pct=100*w_ret,
        weight_kish_n_HEURISTIC=weighted_ess_students,
        n_schools_total=length(schools),n_schools_eligible=n_sc,
        n_schools_lost=length(schools)-n_sc,
        min_students_per_included_school=if(length(sizes_nonzero)) min(sizes_nonzero) else NA_integer_,
        median_students_per_included_school=if(length(sizes_nonzero)) median(sizes_nonzero) else NA_real_,
        max_students_per_included_school=if(length(sizes_nonzero)) max(sizes_nonzero) else NA_integer_,
        school_weight_concentration_n_HEURISTIC=school_weight_concentration,
        sample_review_flag=if(n_sc<min_scenario_schools_for_review ||
                              n/nrow(dat)<min_scenario_unweighted_retention)
          'REVIEW_RESTRICTED_SAMPLE' else 'NO_PRESET_SAMPLE_THRESHOLD_FLAG',
        analysis_status='UNFITTED_SCENARIO_SCREEN_ONLY',stringsAsFactors=FALSE)
      masked[[paste(sn,dom,sep='__')]] <- mask
    }
  }
  sample_table <- do.call(rbind,sample_rows); rownames(sample_table)<-NULL
  pervar_table <- do.call(rbind,pervar_rows); rownames(pervar_table)<-NULL
  write_csv(sample_table,'03_JOINT_COMPLETE_CASE_AND_SCHOOL_COVERAGE_BY_OUTCOME.csv')
  write_csv(pervar_table,'04_PREDICTOR_UNAVAILABILITY_BY_SCENARIO.csv')
  
  # Selection-bias planning check: compare scenario retention across baseline
  # ESCS groups and gender, with the same FINAL student weight used only as a
  # descriptive concentration measure (not a replicate-weight estimate).
  # Quintile cutpoints are unweighted and frozen on the FULL eligible source;
  # they are not re-estimated separately for each model scenario.
  full_escs <- dat[['stdv_escs_index']]
  escs_ok <- observed_mask(full_escs)
  escs_breaks <- unique(as.numeric(stats::quantile(full_escs[escs_ok],
                                                   probs=seq(0,1,0.2),na.rm=TRUE,names=FALSE)))
  if(length(escs_breaks)<3L)
    fail('Cannot construct even coarse full-source ESCS strata for retention diagnostics.')
  escs_strata <- rep('ESCS_missing_or_unavailable',nrow(dat))
  escs_groups <- cut(full_escs[escs_ok],breaks=escs_breaks,
                     include.lowest=TRUE,labels=FALSE)
  escs_strata[escs_ok] <- paste0('ESCS_quantile_group_',escs_groups)
  gender_strata <- as.character(dat[['st_student_gender']])
  gender_strata[!observed_mask(dat[['st_student_gender']])] <- 'Gender_missing_or_unavailable'
  retention_rows <- list()
  for (sn in names(proposed)) for(dom in proposed[[sn]]$domain) {
    eligible <- masked[[paste(sn,dom,sep='__')]]
    for(group_name in c('gender','ESCS_full_source_quantiles')) {
      group <- if(group_name=='gender') gender_strata else escs_strata
      for (lev in sort(unique(group))) {
        sel <- group==lev
        n_base <- sum(sel); n_kept <- sum(sel & eligible)
        w_base <- sum(weights[sel]); w_kept <- sum(weights[sel & eligible])
        retention_rows[[length(retention_rows)+1L]] <- data.frame(
          scenario=sn,outcome=dom,grouping=group_name,group=lev,
          n_full_source=n_base,n_model_available=n_kept,
          unweighted_retention_pct=safe_pct(n_kept,n_base),
          final_weight_mass_retention_pct=if(w_base>0) 100*w_kept/w_base else NA_real_,
          n_schools_model_available=length(unique(sch[sel & eligible])),
          interpretation='DESCRIPTIVE_SELECTION_DIAGNOSTIC_NOT_DESIGN_BASED_INFERENCE',
          stringsAsFactors=FALSE)
      }
    }
  }
  write_csv(do.call(rbind,retention_rows),
            '03b_SCENARIO_RETENTION_BY_GENDER_AND_ESCS_DIAGNOSTIC.csv')
  
  # ---- 8. Evidence-first redundancy, dummy matrix and functional form -----
  # Factor and ordered-factor terms are treated as NOMINAL for model-matrix
  # diagnostics, avoiding R's default orthogonal polynomial contrasts. These
  # are diagnostic encodings; the researcher must approve actual contrasts.
  coding_rows<-list(); rank_rows<-list(); vif_rows<-list(); conflicts<-list()
  for (sn in names(proposed)) {
    v <- proposed[[sn]]$variables
    m <- masked[[paste(sn,proposed[[sn]]$domain[1],sep='__')]]
    if(sum(m)<3L) {
      rank_rows[[sn]] <- data.frame(scenario=sn,n_complete=sum(m),
                                    expanded_columns=NA_integer_,matrix_rank=NA_integer_,
                                    rank_deficient=NA,scaled_condition_number=NA_real_,
                                    matrix_note='Insufficient cases',stringsAsFactors=FALSE)
      next
    }
    dd <- dat[m,v,drop=FALSE]
    for(nm in v) {
      x<-dd[[nm]]
      if(is.ordered(x)) dd[[nm]]<-factor(as.character(x),levels=levels(x),ordered=FALSE)
      if(is.factor(dd[[nm]])) dd[[nm]] <- droplevels(dd[[nm]])
      if(is.character(dd[[nm]])) dd[[nm]]<-factor(dd[[nm]])
      u <- length(unique(as.character(dd[[nm]])))
      cat_type <- is.factor(dd[[nm]]) || is.character(dd[[nm]])
      if(cat_type) {
        labels_present <- as.character(dd[[nm]])
        ct <- table(labels_present)
        min_cat_students <- min(as.integer(ct))
        min_cat_schools <- min(vapply(names(ct),function(label)
          length(unique(sch[m][labels_present==label])),integer(1)))
      } else {
        min_cat_students <- NA_integer_; min_cat_schools <- NA_integer_
      }
      coding_rows[[length(coding_rows)+1L]]<-data.frame(
        scenario=sn,variable=nm,
        source_class=class_note(dat[[nm]]),
        n_observed_categories_or_values=u,
        n_source_levels=if(is.factor(dat[[nm]])) length(levels(dat[[nm]])) else NA_integer_,
        n_levels_in_scenario=if(is.factor(dd[[nm]])) nlevels(dd[[nm]]) else NA_integer_,
        min_category_n_students_if_categorical=min_cat_students,
        min_category_n_distinct_schools_if_categorical=min_cat_schools,
        sparse_category_school_flag=if(cat_type) min_cat_schools<minimum_school_category_n_for_review else FALSE,
        ordered_factor_reinterpreted_nominal_FOR_DIAGNOSTIC=is.ordered(dat[[nm]]),
        n_nonmodel_skip_labels=special_count(dat[[nm]]),
        suggested_check=if(u<=1L) 'NO_VARIATION_IN_SCENARIO' else
          if(is.ordered(dat[[nm]])) 'DECIDE_TREATMENT_VS_ORDINAL_CONTRAST' else
            if(is.factor(dat[[nm]])||is.character(dat[[nm]])) 'VERIFY_CATEGORY_REFERENCE_AND_SPARSE_LEVELS' else
              if(u<=5L) 'REVIEW_NUMERIC_DISCRETE_CODING' else
                'REVIEW_NONLINEARITY_AND_SCALE_IF_SELECTED',
        stringsAsFactors=FALSE)
    }
    onelevel <- v[vapply(dd,function(x) {
      if(is.factor(x)) nlevels(x)<2L else length(unique(x))<2L
    },logical(1))]
    if(length(onelevel)) {
      rank_rows[[sn]]<-data.frame(scenario=sn,n_complete=sum(m),
                                  expanded_columns=NA_integer_,matrix_rank=NA_integer_,
                                  rank_deficient=TRUE,scaled_condition_number=Inf,
                                  matrix_note=paste('No-variation predictor(s):',paste(onelevel,collapse='; ')),
                                  stringsAsFactors=FALSE)
      next
    }
    mm <- tryCatch(stats::model.matrix(~ .,data=dd),error=function(e)e)
    if(inherits(mm,'error')) {
      rank_rows[[sn]]<-data.frame(scenario=sn,n_complete=sum(m),
                                  expanded_columns=NA_integer_,matrix_rank=NA_integer_,
                                  rank_deficient=TRUE,scaled_condition_number=NA_real_,
                                  matrix_note=paste('Model-matrix error:',conditionMessage(mm)),
                                  stringsAsFactors=FALSE)
      next
    }
    xx <- mm[,colnames(mm)!='(Intercept)',drop=FALSE]
    n_dummy <- ncol(xx)
    matrix_rank <- qr(mm)$rank
    rank_deficient <- matrix_rank < ncol(mm)
    if(n_dummy>=2L) {
      sdev<-apply(xx,2L,stats::sd)
      enough <- is.finite(sdev) & sdev>1e-12
      zz <- xx[,enough,drop=FALSE]
      if(ncol(zz)>1L) {
        zz <- scale(zz,center=TRUE,scale=TRUE)
        cc <- crossprod(zz)/(nrow(zz)-1)
        eig <- eigen(cc,symmetric=TRUE,only.values=TRUE)$values
        cond <- if(min(eig)<=1e-10) Inf else sqrt(max(eig)/min(eig))
        if (all(is.finite(eig)) && min(eig)>1e-10) {
          inv <- tryCatch(solve(cc),error=function(e)NULL)
          if(!is.null(inv)) {
            vv <- diag(inv)
            vif_rows[[sn]]<-data.frame(scenario=sn,
                                       expanded_column=colnames(zz),
                                       dummy_column_vif_DESCRIPTIVE=as.numeric(vv),
                                       flag_over_5=as.numeric(vv)>5,
                                       flag_over_10=as.numeric(vv)>10,
                                       stringsAsFactors=FALSE)
          }
        }
      } else cond<-NA_real_
    } else cond<-NA_real_
    rank_rows[[sn]]<-data.frame(scenario=sn,n_complete=sum(m),
                                expanded_columns=ncol(mm),matrix_rank=matrix_rank,
                                rank_deficient=rank_deficient,scaled_condition_number=cond,
                                matrix_note=if(rank_deficient) 'COLLINEAR_OR_ALIAS_REVIEW'
                                else if(is.finite(cond) && cond>30) 'HIGH_SCALED_CONDITION_INDEX_REVIEW'
                                else 'MATRIX_PRELIMINARILY_FULL_RANK',stringsAsFactors=FALSE)
    
    # Approved high-correlation pairs may remain jointly included when
    # conceptually distinct; flag rather than automatically exclude them.
    pj<-which(pair$var_a %in% v & pair$var_b %in% v)
    if(length(pj)) {
      conflicts[[sn]]<-data.frame(scenario=sn,
                                  var_a=pair$var_a[pj],var_b=pair$var_b[pj],
                                  screening_r=as.numeric(pair$pearson_r_unweighted_screen[pj]),
                                  approved_pair_decision=pair$pair_decision[pj],
                                  interpretation='SHARED_SPECIFICATION_REVIEW_ONLY_NO_AUTO_EXCLUSION',
                                  stringsAsFactors=FALSE)
    }
  }
  coding <- if(length(coding_rows)) do.call(rbind,coding_rows) else data.frame()
  rank <- do.call(rbind,rank_rows)
  vif <- if(length(vif_rows)) do.call(rbind,vif_rows) else
    data.frame(scenario=character(),expanded_column=character(),
               dummy_column_vif_DESCRIPTIVE=numeric(),flag_over_5=logical(),
               flag_over_10=logical())
  pairs_shared <- if(length(conflicts)) do.call(rbind,conflicts) else
    data.frame(scenario=character(),var_a=character(),var_b=character(),
               screening_r=numeric(),approved_pair_decision=character(),interpretation=character())
  write_csv(coding,'05_FACTOR_CODING_AND_FUNCTIONAL_FORM_REVIEW.csv')
  write_csv(rank,'06_FULL_MODEL_MATRIX_RANK_AND_CONDITION_SCREEN.csv')
  write_csv(vif,'06b_EXPANDED_COLUMN_VIF_DESCRIPTIVE_NOT_MODEL_SELECTION.csv')
  write_csv(pairs_shared,'06c_APPROVED_CORRELATED_PAIRS_COINCLUDED_IN_SCENARIOS.csv')
  
  # Newly introduced CROSS-BLOCK numeric redundancy cannot be inferred from
  # the 12 already-approved Script 05 pairs. Screen all numeric variables
  # appearing in a proposed scenario at the correct independent unit. Never
  # compute a school-school correlation on student-repeated school values.
  crossblock_rows <- list()
  suggested_vars <- unique(member$variable)
  for (lev in c('student','school')) {
    v_all <- suggested_vars[if(lev=='school')
      grepl('^(sc_|scdv_)',suggested_vars) else
        !grepl('^(sc_|scdv_)',suggested_vars)]
    zdat <- if(lev=='school') school_data else dat
    nums <- v_all[vapply(v_all,function(v) is.numeric(zdat[[v]]) &&
                           !is.factor(zdat[[v]]),logical(1))]
    if(length(nums)<2L) next
    cmb <- utils::combn(nums,2L)
    for(j in seq_len(ncol(cmb))) {
      v1 <- cmb[1,j];v2<-cmb[2,j]
      b1 <- decisions$working_block[match(v1,decisions$cleaned_variable)]
      b2 <- decisions$working_block[match(v2,decisions$cleaned_variable)]
      if(identical(b1,b2)) next
      x<-zdat[[v1]]; y<-zdat[[v2]]
      ok<-observed_mask(x) & observed_mask(y)
      nj<-sum(ok)
      r<-if(nj>=30L && length(unique(x[ok]))>1L &&
            length(unique(y[ok]))>1L)
        suppressWarnings(stats::cor(x[ok],y[ok])) else NA_real_
      if(is.finite(r) && abs(r)>=0.70) {
        crossblock_rows[[length(crossblock_rows)+1L]]<-data.frame(
          level=lev,var_a=v1,var_b=v2,block_a=b1,block_b=b2,
          n_joint_independent_units=nj,unweighted_Pearson_r=r,
          abs_r=abs(r),threshold_for_review=0.70,
          interpretation='NEW_CROSS_BLOCK_PROMPT_NOT_AN_APPROVED_REDUNDANCY_DECISION',
          stringsAsFactors=FALSE)
      }
    }
  }
  crossblock <- if(length(crossblock_rows)) do.call(rbind,crossblock_rows) else
    data.frame(level=character(),var_a=character(),var_b=character(),
               block_a=character(),block_b=character(),n_joint_independent_units=integer(),
               unweighted_Pearson_r=numeric(),abs_r=numeric(),threshold_for_review=numeric(),
               interpretation=character(),stringsAsFactors=FALSE)
  if(nrow(crossblock)) crossblock<-crossblock[order(-crossblock$abs_r),,drop=FALSE]
  write_csv(crossblock,'06d_NEW_CROSS_BLOCK_NUMERIC_CORRELATION_PROMPTS.csv')
  
  # ---- 9. Independent school-level support; no pseudo-replicated schools --
  school_vars <- unique(member$variable[member$level=='school'])
  school_results <- do.call(rbind,lapply(school_vars,function(v) {
    x <- school_data[[v]]
    ok <- observed_mask(x)
    val<-as.character(x[ok]); counts <- sort(table(val),decreasing=TRUE)
    data.frame(variable=v,n_schools_total=length(schools),
               n_schools_observed=sum(ok),n_school_missing=sum(!ok),
               n_distinct_observed=length(counts),
               max_category_count=if(length(counts)) as.integer(counts[1]) else NA_integer_,
               min_category_count=if(length(counts)) as.integer(min(counts)) else NA_integer_,
               modal_fraction=if(length(counts)) as.numeric(counts[1]/sum(counts)) else NA_real_,
               class=class_note(x),
               review_note=if(length(counts)<2L) 'CONSTANT_OR_UNOBSERVED_SCHOOL_MEASURE' else
                 if ((is.factor(x)||is.character(x)) && min(counts)<minimum_school_category_n_for_review)
                   'SPARSE_SCHOOL_CATEGORY_REVIEW' else
                     if(length(counts) && counts[1]/sum(counts)>=0.95)
                       'HIGH_MODAL_SHARE_REVIEW' else 'NO_PRESET_SCHOOL_DISTRIBUTION_FLAG',
               stringsAsFactors=FALSE)
  }))
  school_inv <- do.call(rbind,lapply(school_vars,function(v) {
    x <- dat[[v]]
    splits<-split(as.character(x),sch,drop=TRUE)
    nbad <- sum(vapply(splits,function(z)length(unique(ifelse(is.na(z),'<NA>',z)))>1L,logical(1)))
    data.frame(variable=v,n_schools_inconsistent=nbad,stringsAsFactors=FALSE)
  }))
  school_results <- merge(school_results,school_inv,by='variable',sort=FALSE)
  write_csv(school_results,'07_SCHOOL_LEVEL_INDEPENDENT_DISTRIBUTION_AND_CONSISTENCY.csv')
  # HLM feasibility also requires a school-only design check. A full-rank
  # student-row matrix can conceal the true independent school-level support.
  school_matrix_rows <- list()
  for(sn in names(proposed)) {
    svars <- proposed[[sn]]$variables[
      grepl('^(sc_|scdv_)',proposed[[sn]]$variables)]
    if(!length(svars)) next
    # Distinct school support must be computed AFTER the joint student-level
    # predictor-availability mask, not only from school questionnaire values.
    first_domain <- proposed[[sn]]$domain[1L]
    active_school_ids <- unique(sch[masked[[paste(sn,first_domain,sep='__')]]])
    active_school_mask <- schools %in% active_school_ids
    mschool <- active_school_mask & Reduce(`&`,lapply(svars,function(v)
      observed_mask(school_data[[v]])))
    dschool <- school_data[mschool,svars,drop=FALSE]
    for(v in svars) {
      x<-dschool[[v]]
      if(is.ordered(x)) dschool[[v]]<-factor(as.character(x),levels=levels(x))
      if(is.factor(dschool[[v]])) dschool[[v]]<-droplevels(dschool[[v]])
      if(is.character(dschool[[v]])) dschool[[v]]<-factor(dschool[[v]])
    }
    bad <- svars[vapply(dschool,function(x)
      length(unique(as.character(x)))<2L,logical(1))]
    mm_school <- if(length(bad) || nrow(dschool)<3L) NULL else
      tryCatch(stats::model.matrix(~ .,data=dschool),error=function(e) NULL)
    school_matrix_rows[[sn]]<-data.frame(
      scenario=sn,n_school_level_predictors=length(svars),
      n_schools_with_joint_student_and_school_predictors=length(active_school_ids),
      n_schools_with_school_predictors_complete=nrow(dschool),
      n_school_model_matrix_columns=if(is.null(mm_school)) NA_integer_ else ncol(mm_school),
      independent_school_matrix_rank=if(is.null(mm_school)) NA_integer_ else qr(mm_school)$rank,
      rank_deficient_or_unestimable=if(is.null(mm_school)) TRUE else
        qr(mm_school)$rank<ncol(mm_school),
      review_status=if(length(bad)) paste('ONE_LEVEL:',paste(bad,collapse=';'))
      else if(is.null(mm_school)) 'NO_VALID_SCHOOL_MATRIX'
      else if(qr(mm_school)$rank<ncol(mm_school)) 'SCHOOL_LEVEL_ALIAS_REVIEW'
      else 'PRELIMINARY_SCHOOL_MATRIX_FULL_RANK',
      stringsAsFactors=FALSE)
  }
  school_matrix <- do.call(rbind,school_matrix_rows)
  write_csv(school_matrix,
            '07b_DISTINCT_SCHOOL_ONLY_HLM_MATRIX_FEASIBILITY.csv')
  if(any(school_results$n_schools_inconsistent>0L))
    fail('Inconsistent within-school school-level variable observed; review 07_school results.')
  # Preview weighted school mean ESCS: merely conceptual screening and not
  # an authorised derived model covariate or OECD school-composition index.
  escs <- dat[['stdv_escs_index']]
  means <- vapply(schools,function(s) {
    z <- sch==s & observed_mask(escs)
    if(!any(z)) NA_real_ else sum(weights[z]*escs[z])/sum(weights[z])
  },numeric(1))
  es_school <- data.frame(school_id=schools,
                          n_students=vapply(schools,function(s)sum(sch==s),integer(1)),
                          n_ESCS_observed=vapply(schools,function(s)sum(sch==s & observed_mask(escs)),integer(1)),
                          student_final_weighted_mean_ESCS_PREVIEW=means,
                          construction_status='DESCRIPTIVE_PREVIEW_NOT_APPROVED_FOR_HLM',
                          stringsAsFactors=FALSE)
  write_csv(es_school,'08_SCHOOL_MEAN_ESCS_PREVIEW_NOT_APPROVED_CONSTRUCT.csv')
  
  # ---- 10. Same-sample comparison diagnostics, not tests of significance ---
  nested_rows <- list()
  compare_names <- list(
    c('B1_background_school_scale','I1_in_school_core'),
    c('B1_background_school_scale','O1_out_of_school_core'),
    c('I1_in_school_core','I2_in_school_plus_feedback'),
    c('O1_out_of_school_core','O2_out_of_school_plus_information'),
    c('C1_combined_ict_core','C2_combined_plus_feedback'),
    c('C1_combined_ict_core','L1_combined_plus_dispositions'),
    c('L1_combined_plus_dispositions','L2_combined_plus_instruction'),
    c('M1_math_exposure_reasoning','M2_math_school_staffing'),
    c('C1_combined_ict_core','K1_school_soc_context'),
    c('C1_combined_ict_core','K2_school_resource_context'),
    c('B1_background_school_scale','A1_grade_instead_of_age'),
    c('I1_in_school_core','A2_school_availability_instead_of_quality'),
    c('O1_out_of_school_core','A3_home_ict_availability')
  )
  for(p in compare_names) {
    for(dom in intersect(proposed[[p[1]]]$domain,proposed[[p[2]]]$domain)) {
      m1<-masked[[paste(p[1],dom,sep='__')]]
      m2<-masked[[paste(p[2],dom,sep='__')]]
      overlap<-m1 & m2
      nested_rows[[length(nested_rows)+1L]]<-data.frame(
        scenario_a=p[1],scenario_b=p[2],outcome=dom,
        n_a=sum(m1),n_b=sum(m2),n_common_students=sum(overlap),
        n_common_schools=length(unique(sch[overlap])),
        n_a_only=sum(m1 & !m2),n_b_only=sum(m2 & !m1),
        same_sample_comparison_required=TRUE,
        caution='NO_MODEL_FITTED; use common-sample comparison where substantive coefficient comparisons are planned',
        stringsAsFactors=FALSE)
    }
  }
  write_csv(do.call(rbind,nested_rows),'09_CROSS_SCENARIO_COMMON_SAMPLE_COMPARISONS.csv')
  # Contrast RATCMP2 coverage from original v2 to verified v2.1 in an exactly
  # otherwise identical provisional sensitivity scenario (all 10 PV/domain).
  rat_sens <- proposed[['A4_rATCMP2_reconstruction']]$variables
  mb_old <- Reduce(`&`,lapply(rat_sens,function(nm) observed_mask(if(nm=='scdv_internet_connected_computers') a else dat[[nm]])))
  mb_new <- Reduce(`&`,lapply(rat_sens,function(nm) observed_mask(dat[[nm]])))
  rat_compare <- do.call(rbind,lapply(pv_by_domain,function(pvs) {
    z<-Reduce(`&`,lapply(pvs,function(nm) observed_mask(dat[[nm]])))
    x<-mb_old & z; y<-mb_new & z
    data.frame(outcome=sub('^PV[0-9]+','',pvs[1]),
               n_original_v2=sum(x),n_reconstructed_v21=sum(y),
               n_additional_students=sum(y)-sum(x),
               schools_original_v2=length(unique(sch[x])),
               schools_reconstructed_v21=length(unique(sch[y])),
               model_scenario='A4_rATCMP2_reconstruction',stringsAsFactors=FALSE)
  }))
  write_csv(rat_compare,'10_RATCMP2_VERSION_SENSITIVITY_SAMPLE_ONLY.csv')
  
  # ---- 11. Moderation and cross-level hypothesis preflight ---------------
  # These are theoretical prompts for Script 07+; no interactions created.
  interactions <- data.frame(
    interaction=c('ESCS x paid work','ESCS x weekend digital learning',
                  'ESCS x total homework time','ESCS x ICT self-efficacy',
                  'School digital readiness x subject-lesson ICT use'),
    lower_variable=c('stdv_escs_index','stdv_escs_index','stdv_escs_index',
                     'stdv_escs_index','scdv_digital_learning_preparedness'),
    other_variable=c('stdv_work_for_pay','st_digital_learning_weekend_hours',
                     'st_total_homework_time_all_subjects','icdv_ict_self_efficacy',
                     'icdv_ict_use_subject_lessons'),
    interaction_type=c(rep('student_level_moderation',4),'cross_level_HLM_moderation'),
    researcher_status='HYPOTHESIS_REVIEW_ONLY_NOT_APPROVED_FOR_ESTIMATION',
    note=c('Historical theory-led candidate; evaluate work coding and centering',
           'Consider ordinal functional form; not assumed linear hours',
           'Homework time is not necessarily pre-exposure; justify estimand',
           'Motivated by socioeconomic heterogeneity, not RF causality',
           'Requires school/student centering and enough between-school variation'),
    stringsAsFactors=FALSE)
  for(i in seq_len(nrow(interactions))) {
    vs<-c(interactions$lower_variable[i],interactions$other_variable[i])
    interactions$both_available_in_v21[i]<-all(vs %in% names(dat))
    interactions$both_in_274_inventory[i]<-all(vs %in% candidate_names)
  }
  write_csv(interactions,'11_MODERATION_AND_CROSS_LEVEL_HYPOTHESES_NOT_APPROVED.csv')
  
  # ---- 12. Verify current mapping descriptions and cross-context labels ---
  known_corrections <- data.frame(
    cleaned_variable=c('scdv_computer_availability',
                       'scdv_internet_connected_computers',
                       'stdv_school_absence_3_months',
                       'scdv_teacher_feedback'),
    original_pisa_code=c('RATCMP1','RATCMP2','MISSSC','TEAFDBK'),
    documentation_issue=c('Earlier derived calculation copied from parental involvement',
                          'Earlier inverse ratio wording; verified connected / available',
                          'Earlier typo and skip-code description ambiguity',
                          'Earlier derived calculation copied from digital device policy'),
    action='CONTROLLED_FOUR_DESCRIPTION_REVISION_VERIFIED_NOT_DATA_CHANGED',
    stringsAsFactors=FALSE)
  mj<-match(known_corrections$cleaned_variable,mapping$renamed_variable)
  if(anyNA(mj) ||
     any(fmt(mapping$original_variable_name[mj]) != known_corrections$original_pisa_code))
    fail('The four controlled documentation rows are absent or have changed identities.')
  descriptions <- mapping$derived_variable_calculation[mj]
  # These tests supplement the pinned file hash and ensure the documented
  # calculation directions remain semantically identifiable.
  description_ok <- c(
    grepl('SC004Q02TA',descriptions[1],fixed=TRUE) &&
      grepl('SC004Q01TA',descriptions[1],fixed=TRUE),
    grepl('SC004Q03TA',descriptions[2],fixed=TRUE) &&
      grepl('SC004Q02TA',descriptions[2],fixed=TRUE) &&
      grepl('Seven missing school values reconstructed',descriptions[2],fixed=TRUE),
    grepl('ST260',descriptions[3],fixed=TRUE) &&
      grepl('source missing code 9',descriptions[3],fixed=TRUE),
    grepl('SC193',descriptions[4],fixed=TRUE))
  if(!all(description_ok))
    fail('Controlled mapping description verification failed: ',
         paste(known_corrections$original_pisa_code[!description_ok],collapse=', '))
  known_corrections$mapping_row_present <- TRUE
  known_corrections$current_derived_calculation <- descriptions
  known_corrections$description_verified <- description_ok
  write_csv(known_corrections,'12_CANONICAL_METADATA_DOCUMENTATION_VERIFIED.csv')
  # Confirm the G07 in-school/out-of-school classification is source-
  # accurate for BOTH historical and corrected ICTFEED measures.
  ictfeed_names <- c('icdv_ict_support_feedback',
                     'icdv_ict_support_feedback_self')
  ictfeed_rows <- match(ictfeed_names,mapping$renamed_variable)
  if(anyNA(ictfeed_rows) ||
     any(fmt(mapping$original_variable_name[ictfeed_rows])!='ICTFEED') ||
     any(fmt(mapping$broad_learning_context[ictfeed_rows])!='In and Out'))
    fail('Final G07 ICTFEED learning-context definitions must both be In and Out.')
  write_csv(data.frame(cleaned_variable=ictfeed_names,
                       original_pisa_code='ICTFEED',
                       verified_learning_context='In and Out',
                       status='CURRENT_MAPPING_VALIDATED_NOT_A_MODEL_SELECTION',
                       stringsAsFactors=FALSE),
            '12c_CANONICAL_ICTFEED_CROSS_CONTEXT_VERIFIED.csv')
  map_bridge <- data.frame(
    previous_verified_script05_mapping_md5=previous_script05_mapping_hash,
    script06_controlled_mapping_md5=expected_mapping_hash,
    difference_scope='NONE: Script05 v1.5 and Script06 use the same pinned final mapping',
    non_description_fields_unchanged=TRUE,
    researcher_composite_identity_fields_unchanged=TRUE,
    note=paste('Both runs use the identical current mapping MD5;',
               'upstream Script05 separately linked the historical Script04',
               'RF evidence to this mapping and checked ICTFEED context.',
               'Four derived-calculation descriptions remain source verified.',
               'Neither data version nor approved pair decisions are changed by metadata.'),
    stringsAsFactors=FALSE)
  write_csv(map_bridge,'12b_SCRIPT05_TO_SCRIPT06_MAPPING_PROVENANCE_BRIDGE.csv')
  
  # ---- 13. Researcher-facing recommendations, NEVER automatic approval ----
  review <- rbind(
    data.frame(item='COMMON_OUTCOME_CORE',status='RESEARCHER_REVIEW',
               question='Should ESCS, gender, age and school size define the base survey-weighted adjustment set? Assess baseline school-size sample loss.'),
    data.frame(item='IN_SCHOOL_VS_OUT_OF_SCHOOL',status='RESEARCHER_REVIEW',
               question='Approve context-sensitive I1 and O1 comparisons and explicit cross-context classification for ICTINFO/ICTFEED/ICTEFFIC.'),
    data.frame(item='COMBINED_ICT_PARSIMONY',status='RESEARCHER_REVIEW',
               question='Examine C1 and C2 factor rank/VIF, sample retention, ICT overlaps and theoretical justification before final inclusion.'),
    data.frame(item='LEARNER_AND_INSTRUCTIONAL_ADJUSTMENT',status='RESEARCHER_REVIEW',
               question='Decide whether L1/L2 are robustness expansions, not causal mediators or automatically necessary confounder blocks.'),
    data.frame(item='MATH_SPECIFIC',status='RESEARCHER_REVIEW',
               question='Choose mathematics exposure and reasoning variables; assess staffing/school size and outcome-specific interpretation.'),
    data.frame(item='HLM_CONTEXTUAL_ESCS',status='RESEARCHER_REVIEW',
               question='Before HLM construct school-mean ESCS, choose centering, weighting strategy and contextual estimand; preview is descriptive only.'),
    data.frame(item='RATCMP2',status='RESEARCHER_REVIEW',
               question='Preserve verified seven-school reconstruction; analyse nine remaining missing and 0/0 operational convention as sensitivity.'),
    data.frame(item='QUESTIONNAIRE_MISSINGNESS',status='RESEARCHER_REVIEW',
               question='No imputation of valid/random skips; preserve all 21 holds and 14 secondary classifications; review any future subgroup specifications.'),
    data.frame(item='FUNCTIONAL_FORM',status='RESEARCHER_REVIEW',
               question='Approve continuous versus ordinal/categorical coding, reference categories, sparse levels, scale transformation and nonlinear checks.'),
    data.frame(item='REPLICATE_WEIGHT_DESIGN',status='FUTURE_IMPLEMENTATION',
               question='Future regression must fit 10 PVs per outcome and use W_FSTUWT, all 80 W_FSTURWT replicates, BRR-Fay variance and PV pooling.'),
    data.frame(item='PROVENANCE',status='REVIEW_BEFORE_FINAL_MODEL_FITS',
               question='Document the v2/Script05 to v2.1/Script06 dataset bridge and verify the same final canonical mapping; do not rewrite old hashes.'),
    stringsAsFactors=FALSE)
  write_csv(review,'13_RESEARCHER_MODEL_SPECIFICATION_REVIEW_CHECKLIST.csv')
  
  # ---- 14. Integrity, source change detection and readiness --------------
  tests <- data.frame(
    check=c('v2_and_v21_MD5_equal_verified_values',
            'independent_version_register_contains_PASS',
            'only_seven_school_RATCMP2_reconstruction',
            'all_1098_other_columns_unchanged',
            'student_school_structure_preserved',
            'all_30_PVs_and_81_student_weights_valid',
            'candidate_inventory_274_and_ST307_hold',
            'seven_blocks_and_current_provisional_roles',
            '12_approved_pair_decisions_match_v2_Script05_screen',
            'scenario_predictors_all_present_not_held',
            'scenario_family_has_no_final_regression_claim',
            'school_level_values_invariant',
            'model_availability_excludes_nonadministered_skip_labels',
            'school_only_feasibility_uses_joint_scenario_schools',
            'metadata_inputs_unchanged_during_run'),
    status=rep('PENDING',15),detail=rep('',15),stringsAsFactors=FALSE)
  # NOTE: mark() is a nested closure. Ordinary `<-` here would mutate a
  # *local copy* of tests, leaving every entry PENDING in the parent function.
  # Explicit `<<-` targets the enclosing run_stage2_script06() check table.
  mark <- function(k,ok,detail) {
    j <- match(k, tests$check)
    if (is.na(j)) fail('Unknown integrity-check label: ', k)
    tests$status[j] <<- if (isTRUE(ok)) 'PASS' else 'FAIL'
    tests$detail[j] <<- as.character(detail)
    invisible(NULL)
  }
  mark('v2_and_v21_MD5_equal_verified_values',TRUE,paste(expected_v2_hash,'->',expected_v21_hash))
  mark('independent_version_register_contains_PASS',TRUE,
       paste('Independent:',fmt(register$independent_pairwise_comparison[i21]),
             '| Adoption:',fmt(register$status[i21])))
  mark('only_seven_school_RATCMP2_reconstruction',TRUE,'7 schools, 56 student rows; 263 -> 270 / 279 schools observed')
  mark('all_1098_other_columns_unchanged',is.na(unchanged_nonrat)||unchanged_nonrat==1098L,
       paste('Identical other columns:',unchanged_nonrat))
  mark('student_school_structure_preserved',TRUE,'8,096 students; 279 schools; IDs/order unchanged')
  mark('all_30_PVs_and_81_student_weights_valid',TRUE,'30 PVs, final student weight, 80 BRR-Fay replicates')
  mark('candidate_inventory_274_and_ST307_hold',TRUE,'274 inventory rows; 273 available; ST307 unavailable and held')
  mark('seven_blocks_and_current_provisional_roles',TRUE,'7 researcher-approved blocks; no primary_candidate promotion')
  mark('12_approved_pair_decisions_match_v2_Script05_screen',!is.null(accepted05),
       if(is.null(accepted05)) 'No verified Script05 archive' else accepted05$directory)
  mark('scenario_predictors_all_present_not_held',TRUE,paste(length(spec_vars),'unique candidate measures used in provisional scenarios'))
  mark('scenario_family_has_no_final_regression_claim',TRUE,'All scenarios marked PROVISIONAL_NOT_FINAL')
  mark('school_level_values_invariant',all(school_results$n_schools_inconsistent==0L),
       paste(nrow(school_results),'school predictors checked'))
  mark('model_availability_excludes_nonadministered_skip_labels',
       all(pervar_table$n_unavailable_for_provisional_model >=
             pervar_table$n_system_NA_or_nonfinite + pervar_table$n_valid_skip +
             pervar_table$n_random_skip + pervar_table$n_labelled_nonresponse_or_blank),
       'Non-administered categories excluded only in diagnostic masks; original factor classes/values retained')
  mark('school_only_feasibility_uses_joint_scenario_schools',
       all(school_matrix$n_schools_with_school_predictors_complete <=
             school_matrix$n_schools_with_joint_student_and_school_predictors),
       '07b school-only matrix restricted to schools represented in joint predictor-available scenario samples')
  hashes_after <- vapply(paths,md5,character(1))
  mark('metadata_inputs_unchanged_during_run',identical(hashes_before,hashes_after),
       'All eight authoritative input files read only; hashes checked before and after')
  # Guard against regression of the nested-closure bookkeeping bug.
  if(any(tests$status == 'PENDING') || any(blank(tests$detail)))
    fail('Internal integrity-check bookkeeping error: missing check results. ',
         'Do not treat PENDING as a failed data-integrity test.')
  write_csv(tests,'14_SCRIPT06_INTEGRITY_CHECKS.csv')
  source_manifest <- data.frame(role=names(paths),path=unname(paths),
                                md5_start=unname(hashes_before),md5_end=unname(hashes_after),
                                unchanged=unname(hashes_before==hashes_after),stringsAsFactors=FALSE)
  write_csv(source_manifest,'15_READ_ONLY_AUTHORITATIVE_SOURCE_MANIFEST.csv')
  warn_sample <- sum(sample_table$sample_review_flag=='REVIEW_RESTRICTED_SAMPLE')
  warn_rank <- sum(rank$rank_deficient,na.rm=TRUE)
  warn_coding <- sum(coding$suggested_check=='NO_VARIATION_IN_SCENARIO',na.rm=TRUE)
  warn_school <- sum(school_results$review_note!='NO_PRESET_SCHOOL_DISTRIBUTION_FLAG')
  warn_condition <- sum(is.finite(rank$scaled_condition_number) & rank$scaled_condition_number>30)
  readiness <- data.frame(
    stage='Stage 2 Script 06: cross-block model readiness and parsimony',
    status=if(all(tests$status=='PASS'))
      'PROCEED_TO_RESEARCHER_MODEL_SPECIFICATION_REVIEW_NO_REGRESSION_APPROVAL'
    else 'STOP_INTEGRITY_CHECK_FAILURE',
    modelling_dataset='v2.1 (verified targeted RATCMP2 reconstruction)',
    n_scenarios=length(proposed),n_scenario_outcome_evaluations=nrow(sample_table),
    n_candidates_historical=274,n_candidates_available=273,
    n_current_pair_decisions=nrow(pair),
    n_scenario_outcome_evaluations_flagged_sample=warn_sample,
    n_rank_deficient_model_matrices=warn_rank,
    n_scenario_variable_no_variation_prompts=warn_coding,
    n_scaled_condition_number_over_30=warn_condition,
    n_school_variable_distribution_flags=warn_school,
    n_primary_candidates_final=0,
    substantive_final_model_approval=FALSE,
    limitation='Descriptive diagnostics only; no PV regression, Fay-BRR variance, HLM or causal inference; current final mapping shared with verified Script05 v1.5; supplementary correlations are review-only',
    stringsAsFactors=FALSE)
  write_csv(readiness,'16_SCRIPT06_READINESS_FOR_RESEARCHER_SELECTION.csv')
  write_rds(proposed,'17_PROVISIONAL_MODEL_SPECIFICATIONS_NOT_FINAL.rds')
  # Preserve only membership IDs, not filtered model datasets, so Script 07
  # cannot mistake provisional complete-case subsets for approved samples.
  membership_summary <- lapply(masked,function(mask) sid[mask])
  write_rds(membership_summary,'18_PROVISIONAL_SAMPLE_MEMBERSHIP_IDS_NOT_FINAL.rds')
  guide <- c(
    'SCRIPT 06 | THEORY-LED, READ-ONLY MODEL-READINESS AUDIT',
    paste('Run time:',elapsed_now),paste('Output:',out),
    'Script 05 v1.5 screened v2; this audit uses v2.1. Both use the same pinned final canonical mapping, and both preserve the historical Script04 handoff.',
    'All input checksums were verified; no source files were modified.',
    '01: Full candidate-role and measurement snapshot (all 274 candidates).',
    '02/02b: Provisional theory-led scenarios and proposed variable membership.',
    '03/03b/04: Joint samples, gender/ESCS retention contrasts and coded missingness reasons; NOT final samples.',
    'Full-source ESCS bands in 03b are UNWEIGHTED quantile cutpoints; retained weight shares are descriptive, not replicate-weight estimates.',
    '05/06/06b/06c: Sparse categorical levels, matrix rank, VIF and approved-pair checks.',
    'Expanded-column VIFs are descriptive, not generalized term-level GVIFs.',
    '06d: New cross-block numeric correlations (review threshold |r|>=.70; descriptive, not weighted inference).',
    '06e: Two newly detected Script05 school-level redundancy pairs; neither appears jointly in any provisional scenario; no automatic exclusion.',
    '07/07b: DISTINCT school-level distribution and scenario-available school-only HLM matrix audit.',
    'All 30 PV columns are required nonmissing; diagnostic sample mask is thus identical across outcome domains for each scenario.',
    '08: Weighted school-mean ESCS PREVIEW, not an authorised HLM contextual covariate.',
    '09/10: Same-sample scenario overlap and v2-v2.1 RATCMP2 sample sensitivity.',
    '11: Theoretical moderation prompts, NOT approved interaction models.',
    '12/12b/12c: Four corrected source descriptions, exact same-mapping Script05-to-Script06 provenance and verified two-record ICTFEED cross-context labels.',
    '13: Researcher model-specification review checklist.',
    '14/15/16: Integrity checks, source hashes and conditional readiness.',
    '17/18 RDS: Provisional scenario vectors and sample ID masks, not fitted models.',
    'Questionnaire valid/random skips treated as unadministered for planning; substantive Not applicable category preserved.',
    'No causal claims, regression coefficients, p-values, model-selection thresholds or questionnaire-skip imputation.',
    'Plausible values must be pooled by final design-based scripts; student weight + 80 Fay-BRR replicate weights.',
    'Old b06 model-selected/filtered dataset logic is deliberately not imported.',
    'Before actual inference: approve final role per candidate, coding and contrast choices, ',
    'school-composition definition, sample handling, weight/replicate variance and PV pooling implementation.',
    'HLM school effects are secondary and require their own design and sensitivity justification.'
  )
  writeLines(guide,con=file.path(out,'19_README_AND_METHOD_LIMITATIONS.txt'),useBytes=TRUE)
  
  if(any(tests$status!='PASS')) {
    cat('\nSCRIPT 06 INTEGRITY FAILURES — EXACT CHECKS\n')
    print(tests[tests$status!='PASS',c('check','status','detail'),drop=FALSE],
          row.names=FALSE, right=FALSE)
    fail('Integrity check failure. Detailed evidence: ',
         file.path(out,'14_SCRIPT06_INTEGRITY_CHECKS.csv'),
         '. Do NOT change the accepted RDS or waive the check.')
  }
  cat('\nSTAGE 2 SCRIPT 06 COMPLETE — CROSS-BLOCK MODEL READINESS\n',
      'Modelling RDS: v2.1 (MD5 ',expected_v21_hash,')\n',
      'Historical candidates: 274; available: 273; approved pair decisions: ',nrow(pair),'\n',
      'Provisional model scenarios: ',length(proposed),
      '; scenario-outcome checks: ',nrow(sample_table),'\n',
      'Scenario-outcome sample checks flagged for review: ',warn_sample,'\n',
      'Rank-deficient model matrices: ',warn_rank,'\n',
      'Factor/no-variation prompts: ',warn_coding,'\n',
      'School-distribution prompts: ',warn_school,'\n',
      'Integrity checks: ',sum(tests$status=='PASS'),'/',nrow(tests),' PASS\n',
      'Readiness: ',readiness$status,'\n',
      'Output directory: ',out,'\n',sep='')
  invisible(list(output_dir=out,readiness=readiness,checks=tests,
                 model_scenarios=proposed,scenario_sample_summary=sample_table))
}

# Safe default: run once when sourced. For interactive inspection, predefine
# RUN_SCRIPT06_AUTOMATICALLY <- FALSE then call run_stage2_script06() explicitly.
if(!exists('RUN_SCRIPT06_AUTOMATICALLY',inherits=FALSE) ||
   isTRUE(RUN_SCRIPT06_AUTOMATICALLY)) {
  script06_results <- run_stage2_script06()
}
