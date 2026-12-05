# =============================================================================
# PISA 2022 THAILAND — STAGE 2 SCRIPT 11 v2.0.1 (19 November 2026)
# SECONDARY DESIGN-BASED SPECIFICATIONS / MATCHED-SAMPLE ROBUSTNESS
# =============================================================================
# PURPOSE
#   Follow the verified v2.4 Script 08 v1.2, Script 09 v1.2 and Script 10
#   v2.1.1 hierarchy. Evaluate ONLY the 15 remaining G01–G16-approved
#   specifications (41 model/outcome frames) and the three prespecified
#   I1-I2 / O1-O2 / C1-C2 matched-sample pairs across three outcomes (18
#   paired fits). These G07 pairs are NOT assumed to be mathematically nested:
#   identify exact nesting from current v2.4 matrices; compare identical
#   shared coefficients DESCRIPTIVELY even when specifications are nonnested.
#   Do not infer improvement, significant differences or causal partitions.
#
#   Script 11 is SECONDARY sensitivity/robustness. Do not change the locked
#   Script 10 48 primary or nine U1 joint-test hypothesis families. Report
#   newly estimated secondary coefficients and categorical D1 p-values as
#   exploratory, with no new primary FDR family or model selection by p-value.
#
#   The accepted Script 10 estimation results remain RESEARCHER-REVIEW-PENDING;
#   use them as immutable numerical comparators, not publication-approved
#   primary conclusions. A separate Script 11 estimation token is mandatory.
#
# ANALYTICAL CONTROLS
#   - Source-locked corrected Stage 2 v2.4 RDS and current model masks.
#   - Original Script 07 G10-coded columns and exact model-specific masks.
#   - All ten achievement plausible values; W_FSTUWT; 80 Fay-BRR replicates
#     with rho=0.5, mse=TRUE and full covariance/multivariate PV pooling.
#   - Independent survey, mitools and mitml cross-checks through Scripts 08/09.
#   - Primary Barnard–Rubin complete-data df=79, residual-df and large-sample
#     coefficient sensitivities, and D1/Reiter joint categorical tests.
#   - 274-variable register is a read-only measurement governance crosswalk,
#     never a model-selection, recoding or exclusion mechanism.
#   - Record selection and school/replicate/factor support; no imputation,
#     omitted variables, category collapsing, automatic trimming, HLM or
#     moderation. No implicit approval for later stages.
#
# INSTALL AS
#   scripts/2022/06_inferential_modeling/
#   11_secondary_design_based_models_and_robustness_validation.R
#
# SAFE EXECUTION (NO AUTOMATIC SOURCE RUN)
#   source('scripts/2022/06_inferential_modeling/11_secondary_design_based_models_and_robustness_validation.R')
#   script11_preflight <- run_stage2_script11(mode='preflight')
#
# AFTER INDEPENDENT PREFLIGHT REVIEW, WITH A RESEARCHER-APPROVED REVIEW CSV:
#   script11_estimation <- run_stage2_script11(mode='estimate',
#     preflight_run=script11_preflight$output_dir,
#     approval_csv='data/private/metadata/2022/stage2_script11_review_approved.csv',
#     authorisation='I_AUTHORISE_SCRIPT11_V24_SECONDARY_AND_MATCHED_ESTIMATION')
#
# No fit is executed on source. Every run gets a fresh private directory.
# Output RDS objects contain aggregate coefficients/covariances only; never
# archive student-level IDs, outcome rows, residuals or analysis frames.
# =============================================================================

s11_assert <- function(ok, msg) {
  if(!isTRUE(ok)) stop(paste0('SCRIPT11 CONTROLLED STOP: ',msg),call.=FALSE)
  invisible(TRUE)
}
s11_md5 <- function(p) {
  s11_assert(is.character(p) && length(p)==1L && !is.na(p) && file.exists(p),
             paste('Required source not found:',p))
  unname(tools::md5sum(p))
}
s11_root <- function() 'scripts/2022/06_inferential_modeling'
s11_p <- function(x) file.path(s11_root(),x)
s11_runs <- function() {
  x <- 'output/private/inferential_modeling/2022'
  list(
    script08=file.path(x,'design_based_regression_engine_validation',
                       'run_20261118_211531_pid23000'),
    script09=file.path(x,'inferential_testing_reporting_validation',
                       'run_20261119_080107_pid23000'),
    script10=file.path(x,'primary_design_based_regression',
                       'run_20261119_125225_pid23000'))
}
s11_inputs <- function(runs) {
  b <- runs$script10
  base <- c(
    Script11_source=s11_p('11_secondary_design_based_models_and_robustness_validation.R'),
    Script10_source=s11_p('10_primary_design_based_regression_and_diagnostics.R'),
    Script10_handoff=file.path(b,'19_SCRIPT10_ESTIMATION_HANDOFF_REVIEW_GATED.rds'),
    Script10_checks=file.path(b,'01_SCRIPT10_IMPLEMENTATION_CHECKS.csv'),
    Script10_manifest=file.path(b,'02_PROTECTED_SOURCE_MANIFEST.csv'),
    Script10_primary=file.path(b,'08_PRIMARY_48_BH_BY_ACTUAL_TESTS_REVIEW_GATED.csv'),
    Script10_secondary=file.path(b,'09_SECONDARY_9_U1_BLOCK_TESTS_REVIEW_GATED.csv'),
    Script10_coefficients=file.path(b,'10_PV_POOLED_COEFFICIENTS_CI_REVIEW_GATED.csv'),
    Script10_models=file.path(b,'13_MODEL_DIAGNOSTICS_REVIEW_GATED.csv'),
    Script10_pv_checks=file.path(b,'14_ALL_120_PV_COVARIANCE_CROSSCHECKS.csv'),
    Script10_pv_diagnostics=file.path(b,'15_ALL_120_PV_DESCRIPTIVE_FIT_DIAGNOSTICS.csv'),
    Script10_pooled=file.path(b,'16_POOLED_BETA_AND_COVARIANCE_NO_STUDENT_ROWS.rds'),
    Script10_signed_policy=file.path(b,'17_SIGNED_REPORTING_POLICY_USED_READ_ONLY_COPY.csv'),
    Script10_governance=file.path(b,'24_SELECTED_PREDICTOR_MEASUREMENT_GOVERNANCE_CROSSWALK.csv'),
    Script10_downstream=file.path(b,'26_DOWNSTREAM_MEASUREMENT_AND_CONTEXT_SENSITIVITY_HANDOFF.csv'),
    Script08_handoff=file.path(runs$script08,'06_ENGINE_VALIDATION_HANDOFF_NOT_SUBSTANTIVE_MODELS.rds'),
    Script09_handoff=file.path(runs$script09,'08_INFERENTIAL_TESTING_RULES_HANDOFF_NOT_MODEL_RESULTS.rds'),
    Working_blocks_register='data/private/metadata/2022/pisa2022_274_variable_final_working_blocks.csv')
  base
}
# Byte-locked accepted Script 10 ESTIMATION ARTIFACTS from the user's
# 19 November v2.4 output archive. The canonical Script10 source itself is
# checked via its 17-source manifest (MD5 9acdc1d63cdc28b0dc913ec6dfb300b7),
# not via a potentially different transferred text-file representation.
s11_accepted_artifact_hashes <- function() c(
  Script10_handoff='df61e2d66c1c9db5a1b691f63e255bd6',
  Script10_checks='f091912b74e120c0c8a4b3b6388b37e7',
  Script10_manifest='335e4d78b8e1dec88da8a1256d9e6ff9',
  Script10_primary='22d7a2ff74e1f6627940d1f69ac1e339',
  Script10_secondary='5d8b2a16b4cc1cce4681e488a7914a6b',
  Script10_coefficients='80c0d3dd6d25654bb234505ae162190a',
  Script10_models='ab5340bd6bde91052c36c45c56977cad',
  Script10_pv_checks='3b499db0bdd5165c6b407883ce597b5e',
  Script10_pv_diagnostics='0188b0140866dcde2f72c644b550b045',
  Script10_pooled='6765a6f37962bfa2412f7459861839ae',
  Script10_signed_policy='b9303adffd53e657af13037602234046',
  Script10_governance='581813163293c7ef2e1a121d63f4b12b',
  Script10_downstream='6200b1e9dcb109e7beec9c0c6bf0e994')

s11_prefixes <- function() c('B0','B1','I2','O2','C2','L1','L2','M1',
                             'M2','K1','K2','A2','A3','A4','A5')
s11_primary_models <- function() c('I1_in_school_core','O1_out_of_school_core',
                                   'C1_combined_ict_core','U1_complete_in_out_union')
s11_plan <- function(bundle) {
  forms <- bundle$specifications$formulas
  s11_assert(length(forms)==19L && !anyDuplicated(names(forms)) &&
               all(s11_primary_models() %in% names(forms)),
             'Validated v2.4 model catalogue must contain exactly 19 models.')
  pf <- s11_prefixes()
  ids <- vapply(pf,function(k) {
    hit <- grep(paste0('^',k,'_'),names(forms),value=TRUE)
    s11_assert(length(hit)==1L,paste('Missing or ambiguous approved model:',k))
    hit
  },character(1))
  s11_assert(length(ids)==15L && !anyDuplicated(ids) &&
               setequal(c(unname(ids),s11_primary_models()),names(forms)),
             'The 15 secondary models must be exactly the catalogue remainder.')
  out <- list()
  for(dom in c('MATH','READ','SCIE')) for(k in pf) {
    mod <- unname(ids[[k]])
    if(!dom %in% forms[[mod]]$allowed_outcomes) next
    z <- bundle$specifications$model_masks[[paste(mod,dom,sep='__')]]
    s11_assert(is.logical(z) && !anyNA(z) &&
                 length(z)==nrow(bundle$analysis_view),
               paste('Missing current v2.4 mask:',mod,dom))
    out[[length(out)+1L]] <- data.frame(
      model=mod,prefix=k,outcome=dom,
      analysis_role=if(k %in% c('B0','B1')) 'secondary_background_comparator'
      else 'secondary_specification_and_context_sensitivity',
      approved_n=sum(z),comparison='',
      source_predictors=length(forms[[mod]]$source_variables),
      stringsAsFactors=FALSE)
  }
  z <- do.call(rbind,out)
  rownames(z)<-NULL
  s11_assert(nrow(z)==41L && sum(z$outcome=='MATH')==15L &&
               sum(z$outcome=='READ')==13L && sum(z$outcome=='SCIE')==13L &&
               length(unique(z$model))==15L &&
               !anyDuplicated(z[c('model','outcome')]),
             'The prespecified 41 secondary model–outcome frames have changed.')
  z
}
s11_pairs <- function(plan) {
  out <- data.frame(pair_id=c('I1_I2','O1_O2','C1_C2'),
                    reference_model=c('I1_in_school_core','O1_out_of_school_core',
                                      'C1_combined_ict_core'),
                    secondary_prefix=c('I2','O2','C2'),stringsAsFactors=FALSE)
  out$secondary_model <- vapply(out$secondary_prefix,function(p) {
    x<-unique(plan$model[plan$prefix==p]);s11_assert(length(x)==1L,'Bad pair ID');x
  },character(1))
  out
}
s11_mask <- function(bundle,mod,dom) {
  x<-bundle$specifications$model_masks[[paste(mod,dom,sep='__')]]
  s11_assert(is.logical(x) && !anyNA(x) &&
               length(x)==nrow(bundle$analysis_view),
             paste('Invalid v2.4 mask:',mod,dom))
  x
}
s11_common_frame <- function(loaded,mod,dom,common) {
  # Load the EXACT approved Script 07/08 model extraction, then subselect rows.
  # NEVER reconstruct coding/contrasts from source data or silently drop rows.
  original <- s11_mask(loaded$bundle,mod,dom)
  s11_assert(is.logical(common) && length(common)==length(original) &&
               !anyNA(common) && all(!common | original),
             paste('Matched mask is not a subset of approved model:',mod,dom))
  parent <- loaded$extract(loaded$bundle,mod,dom,comparison=NULL)
  loaded$env08$stage2_p2_assert_approved_frame(loaded$bundle,parent,mod,dom)
  ix <- match(which(common),which(original))
  s11_assert(!anyNA(ix) && length(ix)>1000L,
             'Matched sample indices cannot be mapped to original frame.')
  d <- parent[ix,,drop=FALSE]
  s11_assert(identical(as.character(d$student_id),
                       as.character(loaded$bundle$analysis_view$student_id[common])) &&
               identical(as.character(d$school_id),
                         as.character(loaded$bundle$analysis_view$school_id[common])),
             'Student or school ID/order changed in matched sample.')
  vars<-loaded$bundle$specifications$formulas[[mod]]$source_variables
  for(v in vars) {
    x<-d[[v]]; y<-parent[[v]]
    if(is.factor(x)) {
      s11_assert(identical(levels(x),levels(y)) &&
                   all(table(x)>0) && !is.ordered(x) &&
                   identical(unname(as.matrix(stats::contrasts(x))),
                             unname(as.matrix(stats::contr.treatment(levels(x),base=1L)))),
                 paste('Matched frame loses a coded factor/reference:',mod,dom,v))
    } else s11_assert(identical(x,y[ix]),paste('Changed matched predictor:',v))
  }
  cols <- c('W_FSTUWT',loaded$env08$stage2_p2_rep_columns(),
            loaded$env08$stage2_p2_pv_columns(dom))
  s11_assert(all(vapply(cols,function(v)
    identical(as.numeric(d[[v]]),
              as.numeric(loaded$bundle$analysis_view[[v]][common])),logical(1))),
    'Matched-sample weight, PV or replicate columns are not identical.')
  p <- loaded$env08$stage2_p2_preflight(d,vars,dom)
  s11_assert(qr(p$x)$rank==ncol(p$x) &&
               identical(as.numeric(survey::degf(
                 loaded$env08$stage2_p2_survey_design(d))),79),
             'Matched sample is not full rank or has different design df.')
  list(frame=d,preflight=p)
}
# Independent matched-frame matrix/replicate/cluster support. The common
# sample is not assumed equivalent merely because its full matrix is full rank.
s11_matched_support <- function(frame,pf) {
  X<-pf$x;p<-ncol(X);w<-frame$W_FSTUWT
  W<-as.matrix(frame[pf$rep_cols])
  sch<-as.character(frame$school_id)
  s11_assert(ncol(W)==80L && all(is.finite(W) & W>=0) &&
               all(is.finite(w) & w>0),
             'Invalid matched-sample BRR weights.')
  ranks<-vapply(seq_len(80L),function(j) {
    keep<-W[,j]>0
    if(sum(keep)<p)return(0L)
    qr(sweep(X[keep,,drop=FALSE],1L,sqrt(W[keep,j]),'*'),
       tol=1e-7)$rank
  },integer(1))
  s11_assert(all(ranks==p),
             'At least one paired common-sample Fay-BRR replicate is rank deficient.')
  positive_schools<-vapply(seq_len(80L),function(j)
    length(unique(sch[W[,j]>0])),integer(1))
  s11_assert(all(positive_schools>0),
             'A paired common-sample replicate has no supporting schools.')
  x<-X[,colnames(X)!='(Intercept)',drop=FALSE]
  z<-w/sum(w)
  centre<-colSums(x*z)
  xc<-sweep(x,2L,centre,'-')
  scale<-sqrt(colSums(xc^2*z))
  s11_assert(all(is.finite(scale) & scale>0),
             'Matched weighted predictor has zero variance.')
  xs<-sweep(xc,2L,scale,'/')
  eig<-eigen(crossprod(xs,xs*z),symmetric=TRUE,
             only.values=TRUE)$values
  s11_assert(all(is.finite(eig)) && min(eig)>0,
             'Matched model weighted predictor correlation is singular.')
  sw<-as.numeric(rowsum(w,sch,reorder=FALSE))
  list(min_replicate_rank=min(ranks),
       deficient_replicates=sum(ranks<p),
       min_replicate_positive_students=min(colSums(W>0)),
       min_replicate_positive_schools=min(positive_schools),
       weighted_predictor_condition=sqrt(max(eig)/min(eig)),
       max_school_weight_share=max(sw)/sum(sw),
       kish_effective_school_weight_n=sum(sw)^2/sum(sw^2))
}

# G07 authorises cross-context secondary specifications, NOT an assumption
# that I2/O2/C2 are exact supersets of I1/O1/C1. Diagnose real matrix
# nesting. For nonnested pairs, allow ONLY descriptive matched-sample
# comparisons of exactly identical shared columns and constructs; no F/LRT,
# incremental R^2, or inferential/causal 'added block' interpretation.
s11_pair_matrix_relation <- function(reference_pf,secondary_pf) {
  a <- reference_pf$x; b <- secondary_pf$x
  ra <- colnames(a); rb <- colnames(b)
  s11_assert(is.matrix(a) && is.matrix(b) &&
               nrow(a)==nrow(b) && !anyDuplicated(ra) &&
               !anyDuplicated(rb) && all(is.finite(a)) && all(is.finite(b)),
             'Paired matrices have different rows, duplicate terms or nonfinite values.')
  shared <- intersect(ra,rb)
  s11_assert('(Intercept)' %in% shared && length(shared)>=2L,
             'Matched specifications do not share an estimable named slope.')
  identify <- function(pf) {
    cols<-as.character(pf$coefficients)
    labs<-c('(Intercept)',as.character(pf$term_labels))[pf$assign+1L]
    s11_assert(identical(cols,colnames(pf$x)) && length(labs)==length(cols) &&
                 !anyNA(labs),
               'Paired coefficient/source-term mapping is not internally consistent.')
    stats::setNames(as.character(labs),cols)
  }
  am <- identify(reference_pf); bm <- identify(secondary_pf)
  s11_assert(identical(unname(am[shared]),unname(bm[shared])),
             'Shared paired coefficient names refer to different source terms.')
  equal_shared <- isTRUE(all.equal(
    unname(a[,shared,drop=FALSE]),unname(b[,shared,drop=FALSE]),
    tolerance=1e-12,check.attributes=FALSE))
  s11_assert(equal_shared,
             'The same named coefficient has different values on matched rows.')
  nested <- all(ra %in% rb) && length(rb)>length(ra)
  list(shared=shared,shared_columns_identical=TRUE,
       strict_nested_extension=isTRUE(nested),
       comparison_class=if(nested) 'EXACT_NESTED_EXTENSION_DESCRIPTIVE'
       else 'OVERLAPPING_NON_NESTED_ALTERNATIVE_SPECIFICATIONS',
       reference_only=setdiff(ra,rb),
       secondary_only=setdiff(rb,ra))
}

# Purely artificial numerical fixture: confirms that a nonnested comparison
# is retained descriptively, a true extension is diagnosed, and a corrupted
# same-named shared term is rejected. Does not fit PISA models.
s11_pair_matrix_relation_fixture <- function() {
  a<-cbind('(Intercept)'=rep(1,5),shared=c(2,4,6,8,10),
           ref_specific=c(1,0,1,0,1))
  b<-cbind('(Intercept)'=rep(1,5),shared=c(2,4,6,8,10),
           alternative=c(0,1,0,1,0))
  c<-cbind('(Intercept)'=rep(1,5),shared=c(2,4,6,8,10),
           ref_specific=c(1,0,1,0,1),additional=c(3,2,4,1,5))
  pf<-function(x) list(x=x,coefficients=colnames(x),
                       term_labels=colnames(x)[-1L],assign=as.integer(seq_len(ncol(x))-1L))
  alt<-s11_pair_matrix_relation(pf(a),pf(b))
  ext<-s11_pair_matrix_relation(pf(a),pf(c))
  bad<-b;bad[1L,'shared']<-bad[1L,'shared']+1
  rejected<-inherits(try(s11_pair_matrix_relation(pf(a),pf(bad)),silent=TRUE),
                     'try-error')
  isTRUE(!alt$strict_nested_extension &&
           alt$comparison_class=='OVERLAPPING_NON_NESTED_ALTERNATIVE_SPECIFICATIONS' &&
           ext$strict_nested_extension && rejected)
}

s11_pair_preflight <- function(loaded,pairs) {
  result<-list();i<-0L
  for(j in seq_len(nrow(pairs))) for(dom in c('MATH','READ','SCIE')) {
    ref<-pairs$reference_model[[j]];sec<-pairs$secondary_model[[j]]
    a<-s11_mask(loaded$bundle,ref,dom)
    b<-s11_mask(loaded$bundle,sec,dom)
    cm<-a & b
    x<-s11_common_frame(loaded,ref,dom,cm)
    y<-s11_common_frame(loaded,sec,dom,cm)
    ax<-colnames(x$preflight$x);bx<-colnames(y$preflight$x)
    supp_x<-s11_matched_support(x$frame,x$preflight)
    supp_y<-s11_matched_support(y$frame,y$preflight)
    relation<-s11_pair_matrix_relation(x$preflight,y$preflight)
    av<-loaded$bundle$specifications$formulas[[ref]]$source_variables
    bv<-loaded$bundle$specifications$formulas[[sec]]$source_variables
    w<-loaded$bundle$analysis_view$W_FSTUWT
    s11_assert(all(is.finite(w) & w>0),'Invalid original final weights.')
    alev <- unlist(lapply(x$frame,function(z)
      if(is.factor(z))as.integer(table(z)) else integer(0)))
    blev <- unlist(lapply(y$frame,function(z)
      if(is.factor(z))as.integer(table(z)) else integer(0)))
    i<-i+1L
    result[[i]] <- data.frame(
      pair_id=pairs$pair_id[[j]],outcome=dom,
      reference_model=ref,secondary_model=sec,
      reference_n=sum(a),secondary_n=sum(b),common_n=sum(cm),
      common_schools=length(unique(as.character(x$frame$school_id))),
      reference_only_n=sum(a & !b),secondary_only_n=sum(b & !a),
      reference_weight_retained=sum(w[cm])/sum(w[a]),
      secondary_weight_retained=sum(w[cm])/sum(w[b]),
      reference_p=length(ax),secondary_p=length(bx),
      shared_coefficients=length(relation$shared),
      shared_columns_identical=relation$shared_columns_identical,
      strict_nested_extension=relation$strict_nested_extension,
      comparison_class=relation$comparison_class,
      reference_only_coefficients=length(relation$reference_only),
      secondary_only_coefficients=length(relation$secondary_only),
      reference_only_terms=paste(relation$reference_only,collapse='; '),
      secondary_only_terms=paste(relation$secondary_only,collapse='; '),
      reference_only_source_predictors=paste(setdiff(av,bv),collapse='; '),
      secondary_only_source_predictors=paste(setdiff(bv,av),collapse='; '),
      substantive_test_of_difference_authorised=FALSE,
      reference_min_factor_n=if(length(alev))min(alev) else NA_integer_,
      secondary_min_factor_n=if(length(blev))min(blev) else NA_integer_,
      reference_sparse_factor_levels=sum(alev<30L),
      secondary_sparse_factor_levels=sum(blev<30L),
      minimum_reference_replicate_rank=supp_x$min_replicate_rank,
      minimum_secondary_replicate_rank=supp_y$min_replicate_rank,
      reference_rank_deficient_replicates=supp_x$deficient_replicates,
      secondary_rank_deficient_replicates=supp_y$deficient_replicates,
      minimum_reference_replicate_student_support=supp_x$min_replicate_positive_students,
      minimum_secondary_replicate_student_support=supp_y$min_replicate_positive_students,
      minimum_reference_replicate_school_support=supp_x$min_replicate_positive_schools,
      minimum_secondary_replicate_school_support=supp_y$min_replicate_positive_schools,
      reference_predictor_condition=supp_x$weighted_predictor_condition,
      secondary_predictor_condition=supp_y$weighted_predictor_condition,
      maximum_school_weight_share=supp_x$max_school_weight_share,
      kish_effective_school_weight_n=supp_x$kish_effective_school_weight_n,
      exact_nested_matrix=relation$strict_nested_extension,
      stringsAsFactors=FALSE)
  }
  out<-do.call(rbind,result);rownames(out)<-NULL
  s11_assert(nrow(out)==9L && all(out$common_n>1000L) &&
               all(out$reference_weight_retained>0 & out$reference_weight_retained<=1) &&
               all(out$secondary_weight_retained>0 & out$secondary_weight_retained<=1),
             'Nine prespecified matched-sample pair/outcome audits are invalid.')
  out
}
s11_overlap <- function(loaded,plan) {
  rows<-list()
  for(i in seq_len(nrow(plan))) for(ref in s11_primary_models()[1:3]) {
    mod<-plan$model[[i]];dom<-plan$outcome[[i]]
    a<-s11_mask(loaded$bundle,mod,dom)
    b<-s11_mask(loaded$bundle,ref,dom)
    rows[[length(rows)+1L]] <- data.frame(model=mod,outcome=dom,
                                          primary_comparator=ref,secondary_n=sum(a),primary_n=sum(b),
                                          common_n=sum(a&b),secondary_only_n=sum(a&!b),primary_only_n=sum(b&!a),
                                          stringsAsFactors=FALSE)
  }
  z<-do.call(rbind,rows);rownames(z)<-NULL
  s11_assert(nrow(z)==123L,'Expected 123 secondary/primary sample intersections.')
  z
}
s11_primary_reference <- function(paths,loaded,runs) {
  h<-readRDS(paths[['Script10_handoff']])
  checks<-utils::read.csv(paths[['Script10_checks']],stringsAsFactors=FALSE)
  mf<-utils::read.csv(paths[['Script10_manifest']],stringsAsFactors=FALSE)
  p<-utils::read.csv(paths[['Script10_primary']],stringsAsFactors=FALSE)
  q<-utils::read.csv(paths[['Script10_secondary']],stringsAsFactors=FALSE)
  b<-utils::read.csv(paths[['Script10_coefficients']],stringsAsFactors=FALSE)
  d<-utils::read.csv(paths[['Script10_models']],stringsAsFactors=FALSE)
  cc<-utils::read.csv(paths[['Script10_pv_checks']],stringsAsFactors=FALSE)
  pv<-utils::read.csv(paths[['Script10_pv_diagnostics']],stringsAsFactors=FALSE)
  policy<-utils::read.csv(paths[['Script10_signed_policy']],stringsAsFactors=FALSE)
  s11_assert(is.list(h) && identical(h$version,'script10_v2_1_1') &&
               identical(h$status,'PASS_SCRIPT10_ESTIMATION_CROSSCHECKED_RESEARCHER_REVIEW_PENDING') &&
               identical(h$run_dir,runs$script10) &&
               identical(h$substantive_models_estimated,TRUE) &&
               identical(h$full_covariance_crosschecked,TRUE) &&
               identical(h$publication_ready,FALSE) &&
               identical(h$moderation_HLM_and_sensitivity_authorised,FALSE) &&
               identical(h$primary_hypotheses,48L) &&
               identical(h$secondary_hypotheses,9L) &&
               identical(h$all_10_PVs,TRUE) && identical(h$all_80_FayBRR,TRUE),
             'Script 10 reference is not the accepted current v2.4 review-gated result.')
  s11_assert(nrow(checks)==23L && all(checks$status=='PASS') &&
               nrow(mf)==17L && all(mf$unchanged) &&
               nrow(p)==48L && nrow(q)==9L && nrow(d)==12L &&
               nrow(cc)==120L && nrow(pv)==120L &&
               all(cc$beta_match & cc$full_covariance_match &
                     cc$coefficient_names_identical),
             'Script 10 source, hypothesis families or 120 PV-level crosschecks incomplete.')
  s11_assert(nrow(policy)==1L &&
               identical(policy$approval_status,'APPROVED_FOR_SCRIPT10_ESTIMATION') &&
               identical(policy$coefficient_df_primary,'design_79') &&
               identical(policy$joint_D1_df_primary,'design_79') &&
               identical(policy$primary_family,'primary_48') &&
               identical(policy$secondary_family,'secondary_9') &&
               identical(as.character(policy$primary_adjustment),'BH') &&
               identical(as.character(policy$dependence_sensitivity),'BY') &&
               isTRUE(all.equal(as.numeric(policy$fdr_q),0.05)),
             'Script 10 signed policy does not match the prior researcher decisions.')
  s11_assert(all(is.finite(p$p_unadjusted) & p$p_unadjusted>=0 & p$p_unadjusted<=1) &&
               all(is.finite(q$p_unadjusted) & q$p_unadjusted>=0 & q$p_unadjusted<=1) &&
               !anyDuplicated(p[c('model','outcome','predictor')]) &&
               !anyDuplicated(q[c('reduced_model','full_model','outcome')]) &&
               isTRUE(all.equal(p$p_BH,stats::p.adjust(p$p_unadjusted,'BH'),tolerance=1e-11)) &&
               isTRUE(all.equal(p$p_BY,stats::p.adjust(p$p_unadjusted,'BY'),tolerance=1e-11)) &&
               isTRUE(all.equal(q$p_BH,stats::p.adjust(q$p_unadjusted,'BH'),tolerance=1e-11)) &&
               isTRUE(all.equal(q$p_BY,stats::p.adjust(q$p_unadjusted,'BY'),tolerance=1e-11)),
             'The current 48/9 hypothesis families fail independent BH/BY checks.')
  # Known inherited reporting-field anomaly. Actual numerical inference is
  # verified separately; never misrepresent the old inventory status as fit state.
  stale <- all(p$status=='PRESPECIFIED_NOT_FITTED') &&
    all(q$status=='PRESPECIFIED_NOT_FITTED')
  s11_assert(stale || (all(p$status!='PRESPECIFIED_NOT_FITTED') &&
                         all(q$status!='PRESPECIFIED_NOT_FITTED')),
             'Script 10 status fields are inconsistently inherited; review before use.')
  # Preserve this expected inherited label anomaly as a formal review note,
  # not a runtime warning or an excuse to alter immutable Script 10 files.
  # Validate Script 10's own run-local manifest and full source chain.
  s11_assert(all(c('role','path','md5_before','md5_after','unchanged') %in% names(mf)) &&
               !anyDuplicated(mf$role) &&
               all(file.exists(mf$path)),
             'Script 10 protected manifest is incomplete or has missing source files.')
  mhash<-vapply(as.character(mf$path),s11_md5,character(1))
  s11_assert(identical(unname(mhash),as.character(mf$md5_before)) &&
               identical(as.character(mf$md5_before),as.character(mf$md5_after)) &&
               identical(as.character(mf$md5_before[mf$role=='Script10_source']),
                         s11_md5(paths[['Script10_source']])) &&
               identical(s11_md5(paths[['Script10_signed_policy']]),
                         s11_md5(as.character(mf$path[mf$role=='Researcher_policy_csv']))) &&
               identical(h$policy_md5,s11_md5(as.character(mf$path[mf$role=='Researcher_policy_csv']))) &&
               identical(h$protected_working_blocks_md5,
                         s11_md5(paths[['Working_blocks_register']])),
             'Script 10 source/policy/274-register hashes no longer match accepted run.')
  hhash<-unlist(h$source_MD5,use.names=TRUE)
  s11_assert(length(hhash)==nrow(mf) &&
               identical(unname(hhash[as.character(mf$role)]),
                         as.character(mf$md5_before)),
             'Script 10 handoff source hashes disagree with its protected manifest.')
  s11_assert(identical(h$script08_run,runs$script08) &&
               identical(h$script09_run,runs$script09) &&
               identical(h$measurement_governance_csv,
                         paths[['Script10_governance']]) &&
               identical(h$downstream_measurement_csv,
                         paths[['Script10_downstream']]) &&
               identical(s11_md5(h$measurement_governance_csv),
                         h$measurement_governance_csv_md5) &&
               identical(s11_md5(h$downstream_measurement_csv),
                         h$downstream_measurement_csv_md5),
             'Script 10 measurement/validation handoff is inconsistent.')
  s11_assert(length(loaded$bundle$specifications$model_masks)==53L &&
               length(loaded$bundle$specifications$common_sample_masks)==46L,
             'Historical masks were substituted for the latest v2.4 masks.')
  list(handoff=h,policy=policy,primary=p,secondary=q,coefficients=b,
       model_diagnostics=d,metadata_anomaly=stale,
       summary=data.frame(primary_48=48L,secondary_9=9L,
                          primary_BH_supported=sum(p$p_BH<=0.05),
                          secondary_BH_supported=sum(q$p_BH<=0.05),
                          original_test_tables_inherited_prefit_status_label=stale,
                          current_models_review_gated=TRUE,
                          secondary_tests_added_to_primary_family=0L,
                          stringsAsFactors=FALSE))
}

# All available categories are recorded as constructs, never multiple
# independent substantive predictors merely because they have dummy columns.
s11_factor_inventory <- function(frame,pf,mod,dom) {
  vars<-pf$predictors[vapply(frame[pf$predictors],is.factor,logical(1))]
  if(!length(vars)) return(NULL)
  tm<-data.frame(coefficient=pf$coefficients,
                 term=c('(Intercept)',pf$term_labels)[pf$assign+1L],stringsAsFactors=FALSE)
  do.call(rbind,lapply(vars,function(v) {
    lev<-levels(frame[[v]]); k<-sum(tm$term==v)
    s11_assert(length(lev)>=2L && k==length(lev)-1L &&
                 all(table(frame[[v]])>0),
               paste('Invalid secondary factor/contrast inventory:',mod,dom,v))
    data.frame(model=mod,outcome=dom,predictor=v,
               n_levels=length(lev),n_contrasts=k,
               reference_category=lev[[1L]],
               minimum_unweighted_category_n=min(as.integer(table(frame[[v]]))),
               eligible_whole_factor_D1=k>=2L,
               interpretation='EXPLORATORY_WHOLE_CONSTRUCT_NO_NEW_FDR_FAMILY',
               stringsAsFactors=FALSE)
  }))
}

s11_secondary_coefficients <- function(fit,loaded,mod,dom,role) {
  df_design<-as.numeric(fit$survey_reference_degf_diagnostic)
  df_residual<-df_design-(ncol(fit$preflight$x)-1L)
  s11_assert(identical(df_design,79) && df_residual>4,
             'Secondary model design or residual complete-data df changed.')
  infer<-loaded$env08$stage2_p2_coefficient_inference(fit$pooled,79)
  resid<-loaded$env08$stage2_p2_coefficient_inference(fit$pooled,df_residual)
  large<-loaded$env08$stage2_p2_coefficient_inference(fit$pooled,Inf)
  term_map<-data.frame(coefficient=fit$preflight$coefficients,
                       source_predictor=c('(Intercept)',fit$preflight$term_labels)[fit$preflight$assign+1L],
                       stringsAsFactors=FALSE)
  s11_assert(identical(as.character(infer$term),term_map$coefficient) &&
               identical(as.character(resid$term),term_map$coefficient) &&
               all(is.finite(infer$estimate) & is.finite(infer$se) & infer$se>0),
             'Secondary pooled coefficient-name or standard-error mismatch.')
  infer$model<-mod;infer$outcome<-dom;infer$analysis_role<-role
  infer$source_predictor<-term_map$source_predictor
  infer$p_residual_df_sensitivity<-resid$p_unadjusted
  infer$p_large_sample_sensitivity<-large$p_unadjusted
  infer$df_complete_primary<-79
  infer$df_complete_residual_sensitivity<-df_residual
  infer$inferential_role<-'SECONDARY_EXPLORATORY_UNADJUSTED_NO_NEW_FDR_FAMILY'
  infer$ci_type<-'marginal_95pct_not_simultaneous_not_FDR_adjusted'
  infer
}

s11_secondary_D1 <- function(fit,frame,loaded,mod,dom,role) {
  inv<-s11_factor_inventory(frame,fit$preflight,mod,dom)
  if(is.null(inv)) return(NULL)
  inv<-inv[inv$eligible_whole_factor_D1,,drop=FALSE]
  if(!nrow(inv)) return(NULL)
  term_map<-data.frame(coefficient=fit$preflight$coefficients,
                       term=c('(Intercept)',fit$preflight$term_labels)[fit$preflight$assign+1L],
                       stringsAsFactors=FALSE)
  result<-lapply(seq_len(nrow(inv)),function(i) {
    r<-inv[i,,drop=FALSE]
    cols<-as.character(term_map$coefficient[term_map$term==r$predictor])
    s11_assert(length(cols)==r$n_contrasts,'Whole-factor restriction has wrong columns.')
    design<-loaded$env09$s09_d1_from_per_pv(
      fit$manual,cols,df_complete=79,crosscheck=TRUE)
    residual_df<-79-(ncol(fit$preflight$x)-1L)
    other<-loaded$env09$s09_d1_from_per_pv(
      fit$manual,cols,df_complete=residual_df,crosscheck=TRUE)
    s11_assert(is.finite(design$p) && design$p>=0 && design$p<=1 &&
                 identical(as.integer(design$df1),as.integer(length(cols))) &&
                 is.finite(other$p) && other$p>=0 && other$p<=1,
               'Invalid exploratory whole-factor D1 result.')
    data.frame(model=mod,outcome=dom,analysis_role=role,
               source_predictor=r$predictor,reference_category=r$reference_category,
               n_levels=r$n_levels,numerator_df=design$df1,
               F_statistic=design$F,denominator_df=design$df2,
               p_unadjusted=design$p,p_residual_df_sensitivity=other$p,
               independent_mitml_verified=TRUE,
               inferential_role='EXPLORATORY_WHOLE_FACTOR_NOT_PRIMARY_FDR',
               adjustment='NONE_EXPLORATORY',stringsAsFactors=FALSE)
  })
  do.call(rbind,result)
}
s11_fit_diagnostics <- function(fit,frame,loaded,mod,dom,role) {
  cc<-fit$comparisons
  s11_assert(nrow(cc)==10L &&
               all(cc$coefficient_names_identical & cc$beta_match & cc$full_covariance_match),
             'Secondary model manual/survey PV-level covariance cross-check failed.')
  mi<-loaded$env08$stage2_p2_mitools_crosscheck(fit)
  s11_assert(isTRUE(mi$estimate_match) && isTRUE(mi$full_T_match),
             'Secondary model independent mitools pooled covariance check failed.')
  # Use the exact Script 10 PV residual/leverage diagnostics and covariance
  # conditioning implementation, not an independently improvised replacement.
  pd<-loaded$env10$s10_diagnostics(fit,frame,mod,dom)
  Ubar_c<-loaded$env10$s10_covariance_diagnostics(fit$pooled$Ubar,'Ubar')
  T_c<-loaded$env10$s10_covariance_diagnostics(fit$pooled$T,'total_T')
  per_pv_c<-vapply(fit$manual,function(z)
    loaded$env10$s10_covariance_diagnostics(z$U,'PV_U'),numeric(1))
  w<-frame$W_FSTUWT
  sw<-as.numeric(rowsum(w,as.character(frame$school_id),reorder=FALSE))
  factors<-fit$preflight$predictors[vapply(frame[fit$preflight$predictors],
                                           is.factor,logical(1))]
  lev<-unlist(lapply(factors,function(v)as.integer(table(frame[[v]]))))
  summary<-data.frame(model=mod,outcome=dom,analysis_role=role,
                      n_students=nrow(frame),n_schools=fit$preflight$schools,
                      coefficient_terms=ncol(fit$preflight$x),
                      design_df=as.numeric(fit$survey_reference_degf_diagnostic),
                      model_residual_df=79-(ncol(fit$preflight$x)-1L),
                      min_factor_cell_n=if(length(lev))min(lev) else NA_integer_,
                      factor_cells_below_30=sum(lev<30L),
                      max_school_weight_share=max(sw)/sum(sw),
                      kish_effective_school_weight_count=sum(sw)^2/sum(sw^2),
                      max_beta_manual_survey_difference=max(cc$max_beta_abs_diff),
                      max_covariance_manual_survey_difference=max(cc$max_covariance_abs_diff),
                      mitools_pooled_covariance_difference=mi$max_T_abs_diff,
                      Ubar_correlation_condition=Ubar_c,
                      total_T_correlation_condition=T_c,
                      maximum_PV_correlation_condition=max(per_pv_c),
                      covariance_condition_above_1e8_REVIEW=max(c(Ubar_c,T_c,per_pv_c))>1e8,
                      mean_weighted_R2_PV_DESCRIPTIVE=mean(pd$weighted_r2_DESCRIPTIVE),
                      mean_weighted_RMSE_PV_DESCRIPTIVE=mean(pd$weighted_rmse_DESCRIPTIVE),
                      maximum_weighted_leverage=max(pd$max_weighted_leverage),
                      stringsAsFactors=FALSE)
  s11_assert(nrow(pd)==10L && identical(summary$design_df,79) &&
               all(is.finite(unlist(summary[c('max_beta_manual_survey_difference',
                                              'max_covariance_manual_survey_difference','mitools_pooled_covariance_difference')]))),
             'Secondary model diagnostic calculation is invalid.')
  cc$model<-mod;cc$outcome<-dom
  list(summary=summary,per_pv=pd,crosschecks=cc)
}

s11_matched_decomposition <- function(reference,secondary,matched,pairs) {
  # Algebraic exact identity ONLY. No variance estimate, no significance
  # test of coefficient changes; coefficients must share source constructs.
  output<-list()
  for(i in seq_len(nrow(pairs))) for(dom in c('MATH','READ','SCIE')) {
    pa<-pairs[i,,drop=FALSE]
    ref<-pa$reference_model;sec<-pa$secondary_model;pair<-pa$pair_id
    find_unique<-function(data,mod) {
      x<-data[data$model==mod & data$outcome==dom,,drop=FALSE]
      s11_assert(nrow(x)>0L && !anyDuplicated(x$term),
                 paste('Missing or duplicate coefficient inventory:',mod,dom))
      x
    }
    original_ref<-find_unique(reference,ref)
    original_sec<-find_unique(secondary,sec)
    com_ref<-matched[matched$pair_id==pair & matched$outcome==dom &
                       matched$comparison_side=='reference',,drop=FALSE]
    com_sec<-matched[matched$pair_id==pair & matched$outcome==dom &
                       matched$comparison_side=='secondary',,drop=FALSE]
    s11_assert(nrow(com_ref)>0L && nrow(com_sec)>0L &&
                 setequal(original_ref$term,com_ref$term) &&
                 setequal(original_sec$term,com_sec$term),
               'Matched refits changed original coefficient identities.')
    shared<-Reduce(intersect,list(original_ref$term,original_sec$term,
                                  com_ref$term,com_sec$term))
    s11_assert(length(shared)>=2L,'Too few shared coefficients for comparison.')
    ia<-match(shared,original_ref$term); ib<-match(shared,original_sec$term)
    ic<-match(shared,com_ref$term); id<-match(shared,com_sec$term)
    s11_assert(identical(as.character(original_ref$source_predictor[ia]),
                         as.character(original_sec$source_predictor[ib])) &&
                 identical(as.character(original_ref$source_predictor[ia]),
                           as.character(com_ref$source_predictor[ic])) &&
                 identical(as.character(original_ref$source_predictor[ia]),
                           as.character(com_sec$source_predictor[id])),
               'Shared named coefficients use different source constructs.')
    b0<-original_ref$estimate[ia]; e0<-original_sec$estimate[ib]
    bc<-com_ref$estimate[ic]; ec<-com_sec$estimate[id]
    tot<-e0-b0; a<-bc-b0;b<-ec-bc;c<-e0-ec
    delta<-tot-(a+b+c)
    s11_assert(all(is.finite(delta)) && max(abs(delta))<1e-8,
               'Descriptive sample/specification accounting identity failed.')
    output[[length(output)+1L]] <- data.frame(
      pair_id=pair,outcome=dom,reference_model=ref,secondary_model=sec,
      term=shared,source_predictor=original_ref$source_predictor[ia],
      intercept=shared=='(Intercept)',
      beta_reference_original=b0,beta_secondary_original=e0,
      beta_reference_common=bc,beta_secondary_common=ec,
      total_observed_change=tot,reference_sample_shift=a,
      exact_matched_sample_specification_contrast=b,
      secondary_sample_shift=c,identity_remainder=delta,
      difference_inference='NOT_ESTIMATED_NO_COVARIANCE_OF_TWO_MODEL_DIFFERENCE',
      interpretation='DESCRIPTIVE_ACCOUNTING_ONLY_NOT_CAUSAL',
      stringsAsFactors=FALSE)
  }
  do.call(rbind,output)
}
s11_unmatched_shared <- function(secondary,primary,overlap) {
  rows<-list()
  keys<-unique(secondary[c('model','outcome')])
  for(i in seq_len(nrow(keys))) for(ref in s11_primary_models()[1:3]) {
    mod<-keys$model[[i]];dom<-keys$outcome[[i]]
    a<-secondary[secondary$model==mod & secondary$outcome==dom,,drop=FALSE]
    b<-primary[primary$model==ref & primary$outcome==dom,,drop=FALSE]
    same<-intersect(setdiff(a$term,'(Intercept)'),b$term)
    if(!length(same)) next
    ia<-match(same,a$term);ib<-match(same,b$term)
    ok<-as.character(a$source_predictor[ia])==
      as.character(b$source_predictor[ib])
    same<-same[ok];ia<-ia[ok];ib<-ib[ok]
    if(!length(same)) next
    ov<-overlap[overlap$model==mod & overlap$outcome==dom &
                  overlap$primary_comparator==ref,,drop=FALSE]
    s11_assert(nrow(ov)==1L,'Missing sample-overlap record.')
    rows[[length(rows)+1L]]<-data.frame(
      secondary_model=mod,primary_model=ref,outcome=dom,
      coefficient=same,source_predictor=a$source_predictor[ia],
      secondary_estimate=a$estimate[ia],primary_estimate=b$estimate[ib],
      secondary_ci_lower=a$ci_lower[ia],secondary_ci_upper=a$ci_upper[ia],
      primary_ci_lower=b$ci_lower[ib],primary_ci_upper=b$ci_upper[ib],
      secondary_n=ov$secondary_n,primary_n=ov$primary_n,common_n=ov$common_n,
      interpretive_limit='UNMATCHED_SAMPLES_NO_POOLED_TEST_OF_DIFFERENCES',
      stringsAsFactors=FALSE)
  }
  s11_assert(length(rows)>0L,'No shared coefficient comparisons available.')
  do.call(rbind,rows)
}

# Researcher review policy is created in PREFLIGHT as a TEMPLATE only; it
# requires an independent subsequent signature AND a specific estimation token.
s11_review_template <- function(outdir,handoff_md5,script10_md5,register_md5,flags) {
  data.frame(
    approval_status='PENDING_SCRIPT11_RESEARCHER_REVIEW',
    approved_by='RESEARCHER_SIGNATURE_REQUIRED',
    approval_date='YYYY-MM-DD',
    preflight_run=outdir,preflight_handoff_md5=handoff_md5,
    protected_script10_handoff_md5=script10_md5,
    protected_working_blocks_md5=register_md5,
    reviewed_secondary_model_plan='REVIEW_REQUIRED_41_MODELS_15_SPECIFICATIONS',
    reviewed_matched_pair_plan='REVIEW_REQUIRED_3_PAIRS_9_SAMPLES',
    reviewed_measurement_governance='REVIEW_REQUIRED_274_VARIABLE_CROSSWALK',
    reviewed_factor_and_replicate_support='REVIEW_REQUIRED_MODEL_AND_SCHOOL_SUPPORT',
    reviewed_script10_metadata_note='REVIEW_REQUIRED_INHERITED_STATUS_LABEL',
    review_flags_n=as.integer(flags),
    exploratory_inference_policy='SECONDARY_DESCRIPTIVE_UNADJUSTED_NO_NEW_PRIMARY_FDR',
    df_primary='design_79',df_sensitivity='model_residual_and_large_sample',
    missingness_policy='APPROVED_V24_COMPLETE_CASE_AND_MATCHED_MASKS_ONLY',
    downstream_plan='G10_G12_G13_G14_G15_MEASUREMENT_MODERATION_HLM_SEPARATELY_GATED',
    reviewer_rationale='REPLACE_WITH_SUBSTANTIVE_RESEARCHER_RATIONALE',
    stringsAsFactors=FALSE)
}
s11_read_review <- function(path,preflight_dir,preflight_md5,
                            s10_handoff_md5,register_md5,flags) {
  s11_assert(file.exists(path) && !dir.exists(path),
             'Signed Script 11 secondary-estimation review CSV is absent.')
  p<-utils::read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
  required<-names(s11_review_template(preflight_dir,preflight_md5,
                                      s10_handoff_md5,register_md5,flags))
  s11_assert(nrow(p)==1L && identical(names(p),required),
             'Researcher review CSV must contain the original 19 fields, in order.')
  s11_assert(identical(p$approval_status,'APPROVED_FOR_SCRIPT11_ESTIMATION') &&
               identical(p$preflight_run,preflight_dir) &&
               identical(p$preflight_handoff_md5,preflight_md5) &&
               identical(p$protected_script10_handoff_md5,s10_handoff_md5) &&
               identical(p$protected_working_blocks_md5,register_md5) &&
               identical(as.integer(p$review_flags_n),as.integer(flags)),
             'Signed review does not match the current source-bound preflight.')
  s11_assert(grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$',p$approval_date) &&
               !is.na(as.Date(p$approval_date)) &&
               nzchar(trimws(p$approved_by)) &&
               !grepl('REQUIRED|REPLACE|PENDING|YYYY',p$approved_by,ignore.case=TRUE) &&
               nchar(trimws(p$reviewer_rationale))>=120L &&
               !grepl('^REPLACE_',p$reviewer_rationale),
             'Researcher name, ISO approval date or review rationale incomplete.')
  expected<-c(
    reviewed_secondary_model_plan='REVIEWED_41_MODELS_15_SPECIFICATIONS',
    reviewed_matched_pair_plan='REVIEWED_3_PAIRS_9_SAMPLES',
    reviewed_measurement_governance='REVIEWED_274_VARIABLE_CROSSWALK',
    reviewed_factor_and_replicate_support='REVIEWED_MODEL_AND_SCHOOL_SUPPORT',
    reviewed_script10_metadata_note='REVIEWED_INHERITED_STATUS_LABEL',
    exploratory_inference_policy='SECONDARY_DESCRIPTIVE_UNADJUSTED_NO_NEW_PRIMARY_FDR',
    df_primary='design_79',df_sensitivity='model_residual_and_large_sample',
    missingness_policy='APPROVED_V24_COMPLETE_CASE_AND_MATCHED_MASKS_ONLY',
    downstream_plan='G10_G12_G13_G14_G15_MEASUREMENT_MODERATION_HLM_SEPARATELY_GATED')
  s11_assert(all(vapply(names(expected),function(n)
    identical(as.character(p[[n]]),unname(expected[[n]])),logical(1))),
    'Researcher review changed the approved methodological conventions.')
  p
}

run_stage2_script11 <- function(
    mode=c('preflight','estimate'),
    preflight_run=NULL,approval_csv=NULL,authorisation=NULL,
    output_root='output/private/inferential_modeling/2022/secondary_design_based_robustness',
    ...) {
  mode<-match.arg(mode)
  s11_assert(length(list(...))==0L,'Unknown Script 11 arguments.')
  if(mode=='preflight')
    s11_assert(is.null(preflight_run) && is.null(approval_csv) &&
                 is.null(authorisation),
               'Preflight cannot be passed an estimation authorisation.')
  else
    s11_assert(identical(authorisation,
                         'I_AUTHORISE_SCRIPT11_V24_SECONDARY_AND_MATCHED_ESTIMATION') &&
                 is.character(preflight_run) && length(preflight_run)==1L &&
                 !is.na(preflight_run) && dir.exists(preflight_run) &&
                 is.character(approval_csv) && length(approval_csv)==1L &&
                 !is.na(approval_csv) && file.exists(approval_csv),
               'Estimation requires explicit token, reviewed preflight and signed Script 11 CSV.')
  started<-Sys.time()
  outdir<-file.path(output_root,paste0(
    'run_',format(started,'%Y%m%d_%H%M%S'),'_pid',Sys.getpid()))
  s11_assert(!dir.exists(outdir),'Refusing to overwrite an existing run.')
  s11_assert(isTRUE(dir.create(outdir,recursive=TRUE,showWarnings=FALSE)),
             'Cannot create private Script 11 run directory.')
  runs<-s11_runs()
  paths<-s11_inputs(runs)
  if(mode=='estimate') paths<-c(paths,
                                Script11_review_approval=approval_csv,
                                Script11_preflight_handoff=file.path(preflight_run,
                                                                     '12_SCRIPT11_PREFLIGHT_HANDOFF_NOT_AUTHORISED.rds'),
                                Script11_preflight_plan=file.path(preflight_run,
                                                                  '03_SECONDARY_41_MODEL_PREFLIGHT_NOT_ESTIMATES.csv'),
                                Script11_preflight_pairs=file.path(preflight_run,
                                                                   '04_NINE_PAIR_PREFLIGHT_NOT_ESTIMATES.csv'),
                                Script11_preflight_governance=file.path(preflight_run,
                                                                        '24_SECONDARY_MEASUREMENT_GOVERNANCE_CROSSWALK.csv'))
  checks<-list();warnings_seen<-character();error_message<-''
  before<-NULL;resolved_before<-NULL;manifest<-NULL
  loaded<-NULL;ref<-NULL;plan<-NULL;preflight<-NULL;pairs<-NULL
  paired_preflight<-NULL;overlap<-NULL;factors<-NULL;measurement<-NULL
  factor_support<-NULL;selection<-NULL;flag_table<-NULL;progress<-NULL;paired_progress<-NULL
  policy<-NULL;prior<-NULL
  secondary_coef<-list();secondary_models<-list();secondary_cc<-list()
  secondary_pv<-list();secondary_pooled<-list();joint_parts<-list()
  matched_coef<-list();matched_models<-list();matched_cc<-list()
  matched_pv<-list();matched_pooled<-list();decomposition<-NULL;unmatched<-NULL
  nflags<-NA_integer_
  save_csv<-function(x,name) utils::write.csv(x,file.path(outdir,name),
                                              row.names=FALSE,na='')
  save_rds_atomic<-function(x,name) {
    target<-file.path(outdir,name)
    s11_assert(!file.exists(target),paste('Refusing output overwrite:',name))
    tmp<-tempfile('s11_tmp_',tmpdir=outdir,fileext='.rds.tmp')
    on.exit(if(file.exists(tmp))unlink(tmp),add=TRUE)
    saveRDS(x,tmp,version=3)
    s11_assert(isTRUE(file.rename(tmp,target)),
               'Atomic RDS write/rename failed.')
    invisible(target)
  }
  record<-function(check,valid,note='') {
    yes<-isTRUE(valid)
    checks[[length(checks)+1L]] <<- data.frame(check=check,
                                               status=if(yes)'PASS' else 'FAIL',note=as.character(note),
                                               stringsAsFactors=FALSE)
    if(!yes) stop(paste('SCRIPT11 VALIDATION FAILED:',check,note),call.=FALSE)
    invisible(TRUE)
  }
  success<-tryCatch(withCallingHandlers({
    record('packages_available',all(vapply(c('survey','mitools','mitml'),
                                           requireNamespace,logical(1),quietly=TRUE)),
           'No automatic package installation.')
    record('all_current_protected_sources_exist',all(file.exists(paths)),
           paste(names(paths)[!file.exists(paths)],collapse=', '))
    record('canonical_Script11_file_saved_and_parseable',
           file.info(paths[['Script11_source']])$size>20000L &&
             length(parse(file=paths[['Script11_source']]))>0L,
           'Source this saved file from the PhD repository root.')
    before<-vapply(paths,s11_md5,character(1))
    resolved_before<-vapply(paths,normalizePath,character(1),
                            winslash='/',mustWork=TRUE)
    record('no_empty_or_unreadable_source',
           all(nzchar(before) & before!='d41d8cd98f00b204e9800998ecf8427e'),
           'All protected source hashes must be nonempty.')
    fixed10<-s11_accepted_artifact_hashes()
    record('accepted_Script10_result_artifact_hashes_exact',
           identical(unname(before[names(fixed10)]),unname(fixed10)),
           'Protect the actual accepted Nov 19 output CSV/RDS bytes; do not use old v1.2 results.')
    # Import the validated Script10 functions without automatically sourcing a
    # new Script10 preflight; its own loader verifies Script08/09 and v2.4.
    env10<-new.env(parent=globalenv())
    assign('RUN_SCRIPT10_AUTOMATICALLY',FALSE,envir=env10)
    sys.source(paths[['Script10_source']],envir=env10)
    s11_assert(is.function(env10$s10_load_upstream) &&
                 is.function(env10$s10_preflight_one) &&
                 is.function(env10$s10_measurement_governance_crosswalk),
               'Verified current Script 10 interfaces are not available.')
    ten_inputs<-env10$s10_inputs(runs$script08,runs$script09,
                                 paths[['Script10_source']])
    loaded<-env10$s10_load_upstream(ten_inputs)
    loaded$env10<-env10
    record('validated_script08_v12_script09_v12_v24_hierarchy',
           identical(loaded$h08$status,'PASS_ENGINE_AND_V24_HANDOFF_VALIDATION_ONLY') &&
             identical(loaded$h09$status,'PASS_INFERENTIAL_TESTING_RULES_VALIDATION_ONLY') &&
             identical(loaded$bundle$specifications$version,'script08_v1_2_v24_masks') &&
             identical(loaded$h08$canonical_data_md5,
                       '0bc0acaa5df72ef57b307727568261b2') &&
             identical(s11_md5(paths[['Working_blocks_register']]),
                       '8a763bae5cd1dea8d1b868b22b09ee78'),
           'Historical v2.1 masks or old Script10 numerical functions must not be used.')
    ref<-s11_primary_reference(paths,loaded,runs)
    record('accepted_Script10_v211_estimation_and_policy_source_locked',
           identical(ref$handoff$version,'script10_v2_1_1') &&
             nrow(ref$coefficients)>0L &&
             identical(ref$summary$primary_48,48L) &&
             identical(ref$summary$secondary_9,9L),
           'Uses current 19 November v2.4 results as immutable comparators.')
    record('Script10_actual_test_status_metadata_anomaly_logged',
           is.logical(ref$metadata_anomaly) && length(ref$metadata_anomaly)==1L,
           'Inherited PRESPECIFIED_NOT_FITTED label is metadata only; fitted p-values and PV results verified.')
    plan<-s11_plan(loaded$bundle)
    record('fifteen_approved_secondary_models_41_outcomes_locked',
           nrow(plan)==41L && length(unique(plan$model))==15L &&
             all(plan$approved_n>1000L),
           'Use exact current v2.4 masks; no historical hard-coded sample sizes.')
    # All current v2.4 approved model frames, tested by the same validation
    # code as Script10, including all 80 replicate-weight matrix ranks.
    pf<-lapply(seq_len(nrow(plan)),function(i)
      env10$s10_preflight_one(loaded,plan[i,,drop=FALSE]))
    preflight<-do.call(rbind,pf)
    record('all_41_secondary_design_based_preflights_full_rank',
           nrow(preflight)==41L &&
             all(preflight$n_students==plan$approved_n) &&
             all(preflight$survey_design_df==79) &&
             all(preflight$min_replicate_rank==preflight$coefficient_columns) &&
             all(preflight$n_replicates_rank_deficient==0L) &&
             all(preflight$plausible_values==10L & preflight$replicate_weights==80L),
           'No fitting; all approved secondary masks and 80 BRR ranks checked.')
    # The same model's sample must be identical across permitted domains.
    same_mask<-vapply(unique(plan$model),function(m) {
      ds<-plan$outcome[plan$model==m]
      a<-s11_mask(loaded$bundle,m,ds[[1L]])
      all(vapply(ds,function(d)identical(s11_mask(loaded$bundle,m,d),a),
                 logical(1)))
    },logical(1))
    record('approved_secondary_samples_cross_domain_consistent',all(same_mask),
           'Plausible values are never used as a sample-selection rule.')
    record('artificial_matched_pair_nesting_and_shared_term_fixture',
           s11_pair_matrix_relation_fixture(),
           'Allow nonnested approved alternatives for descriptive comparison only; reject mismatched shared columns.')
    pairs<-s11_pairs(plan)
    paired_preflight<-s11_pair_preflight(loaded,pairs)
    record('three_predeclared_pairs_nine_valid_common_sample_comparisons',
           nrow(paired_preflight)==9L &&
             all(paired_preflight$shared_columns_identical) &&
             all(paired_preflight$shared_coefficients>=2L) &&
             all(paired_preflight$reference_weight_retained>0) &&
             all(paired_preflight$secondary_weight_retained>0),
           'Matched comparisons are validated by exact common rows, source terms and shared design columns; nesting is diagnosed, not assumed.')
    overlap<-s11_overlap(loaded,plan)
    record('all_123_primary_secondary_sample_overlaps_recorded',
           nrow(overlap)==123L &&
             all(overlap$common_n<=pmin(overlap$primary_n,overlap$secondary_n)),
           'Unmatched comparisons are descriptive only.')
    # Register audit: no model inclusion changes, no source recoding or
    # substitution. Every selected secondary predictor must reconcile.
    measurement<-env10$s10_measurement_governance_crosswalk(
      loaded,ten_inputs,plan)
    record('all_secondary_predictors_reconciled_to_current_274_register',
           isTRUE(measurement$all_selected_present) &&
             nrow(measurement$crosswalk)>0L &&
             identical(measurement$register_checksum,
                       s11_md5(paths[['Working_blocks_register']])),
           'Candidate register measurement qualifications never override G01–G16 decisions.')
    factor_support<-env10$s10_factor_support(loaded,plan)
    record('all_secondary_factor_level_school_replicate_support_reported',
           is.data.frame(factor_support) && nrow(factor_support)>0L &&
             all(factor_support$minimum_positive_weight_replicate_student_n>=0) &&
             all(factor_support$minimum_positive_weight_replicate_school_n>=0),
           'No automatic category merging, dropping or data winsorisation.')
    selection<-env10$s10_selection_diagnostics(loaded,plan)
    record('secondary_ESCS_gender_differential_retention_audit_complete',
           is.list(selection) && is.data.frame(selection$rows) &&
             nrow(selection$rows)>0L &&
             all(is.finite(selection$rows$weighted_retention)),
           'Retain complete-case selection by socioeconomic quintile and gender; no imputation.')
    inventories<-list()
    for(i in seq_len(nrow(plan))) {
      r<-plan[i,,drop=FALSE]
      d<-env10$s10_frame(loaded,r$model,r$outcome)
      p<-loaded$env08$stage2_p2_preflight(d,
                                          loaded$bundle$specifications$formulas[[r$model]]$source_variables,
                                          r$outcome)
      x<-s11_factor_inventory(d,p,r$model,r$outcome)
      if(!is.null(x))inventories[[length(inventories)+1L]]<-x
    }
    factors<-if(length(inventories))do.call(rbind,inventories) else
      data.frame(model=character(),outcome=character(),predictor=character(),
                 eligible_whole_factor_D1=logical(),stringsAsFactors=FALSE)
    record('secondary_categorical_whole_factor_test_inventory_complete',
           !anyDuplicated(factors[c('model','outcome','predictor')]) &&
             all(factors$n_contrasts>=1L) &&
             all(factors$eligible_whole_factor_D1==(factors$n_contrasts>=2L)),
           'Multi-contrast constructs are tested jointly but NOT in a new FDR family.')
    flag_table<-data.frame(
      item=c(paste(preflight$model,preflight$outcome,sep='__'),
             paste(paired_preflight$pair_id,paired_preflight$outcome,sep='__')),
      review_flag=c(
        preflight$n_factor_levels_under_30_REVIEW>0L |
          preflight$weighted_predictor_condition_number>30 |
          preflight$largest_school_weight_share>0.05 |
          preflight$replicate_school_support_below_100_REVIEW,
        !paired_preflight$strict_nested_extension |
          paired_preflight$reference_sparse_factor_levels>0 |
          paired_preflight$secondary_sparse_factor_levels>0 |
          paired_preflight$common_schools<100L |
          paired_preflight$reference_predictor_condition>30 |
          paired_preflight$secondary_predictor_condition>30 |
          paired_preflight$maximum_school_weight_share>0.05 |
          paired_preflight$minimum_reference_replicate_school_support<100L |
          paired_preflight$minimum_secondary_replicate_school_support<100L),
      item_type=c(rep('approved_secondary_model',nrow(preflight)),
                  rep('matched_sensitivity_pair',nrow(paired_preflight))),
      stringsAsFactors=FALSE)
    nflags<-as.integer(sum(flag_table$review_flag))
    record('measurement_and_sample_support_flags_not_silently_dropped',
           length(nflags)==1L && !is.na(nflags) &&
             nrow(measurement$review)<=nrow(measurement$crosswalk),
           'Flagged cases and source reviews are preserved for researcher review.')
    progress<-plan[c('model','outcome','analysis_role')]
    progress$status<-'NOT_ESTIMATED'
    paired_progress<-do.call(rbind,lapply(seq_len(nrow(paired_preflight)),function(i) {
      r<-paired_preflight[i,,drop=FALSE]
      data.frame(pair_id=r$pair_id,outcome=r$outcome,
                 model=c(r$reference_model,r$secondary_model),
                 comparison_side=c('reference','secondary'),common_n=r$common_n,
                 status='NOT_ESTIMATED',stringsAsFactors=FALSE)
    }))
    if(mode=='estimate') {
      prior<-readRDS(paths[['Script11_preflight_handoff']])
      record('reviewed_source_bound_Script11_preflight_verified',
             is.list(prior) && identical(prior$version,'script11_v2_0_1') &&
               prior$status %in% c('PASS_SCRIPT11_PREFLIGHT_ONLY_NO_ESTIMATES',
                                   'PASS_SCRIPT11_PREFLIGHT_WITH_FLAGS_NO_ESTIMATES') &&
               identical(prior$run_dir,preflight_run) &&
               identical(prior$substantive_models_estimated,FALSE) &&
               identical(prior$expected_secondary_frames,41L) &&
               identical(prior$expected_paired_fits,18L) &&
               identical(prior$review_flags_n,nflags) &&
               identical(prior$source_MD5,
                         as.list(before[names(prior$source_MD5)])) &&
               identical(prior$secondary_plan_md5,
                         s11_md5(paths[['Script11_preflight_plan']])) &&
               identical(prior$pair_plan_md5,
                         s11_md5(paths[['Script11_preflight_pairs']])) &&
               identical(prior$governance_md5,
                         s11_md5(paths[['Script11_preflight_governance']])),
             'Reviewed preflight or protected source changed; rerun preflight.')
      policy<-s11_read_review(approval_csv,preflight_run,
                              s11_md5(paths[['Script11_preflight_handoff']]),
                              s11_md5(paths[['Script10_handoff']]),
                              s11_md5(paths[['Working_blocks_register']]),nflags)
      record('signed_Script11_secondary_estimation_approval_validated',TRUE,
             'Researcher approved 41 secondary fits and 18 common-sample sensitivity fits.')
      # The parent fit objects and all student-row data remain in memory only.
      # Aggregate-only checkpoints are not authoritative unless the whole
      # run succeeds and its handoff is saved and independently read back.
      checkpoints<-file.path(outdir,'checkpoints_INCOMPLETE_UNLESS_RUN_PASS')
      s11_assert(dir.create(checkpoints,showWarnings=FALSE),
                 'Cannot create aggregate checkpoint directory.')
      write_checkpoint<-function(name,obj) {
        target<-file.path(checkpoints,name)
        s11_assert(!file.exists(target),'Duplicate aggregate checkpoint.')
        tmp<-tempfile('s11_fit_',tmpdir=checkpoints,fileext='.rds.tmp')
        on.exit(if(file.exists(tmp))unlink(tmp),add=TRUE)
        saveRDS(obj,tmp,version=3)
        s11_assert(isTRUE(file.rename(tmp,target)),
                   'Cannot atomically save aggregate-only checkpoint.')
      }
      extractor<-function(bundle,model,outcome,comparison=NULL) {
        s11_assert(is.null(comparison),
                   'Only approved model-specific masks allowed for secondary catalogue fits.')
        loaded$extract(bundle,model,outcome,comparison=NULL)
      }
      for(i in seq_len(nrow(plan))) {
        r<-plan[i,,drop=FALSE]
        fit<-loaded$env08$stage2_p2_fit_approved_model(
          bundle=loaded$bundle,extract_model_frame=extractor,
          model=r$model,domain=r$outcome,comparison=NULL,
          substantive_authorised=TRUE,independently_crosscheck=TRUE,
          validation_handoff=loaded$h08)
        d<-env10$s10_frame(loaded,r$model,r$outcome)
        ci<-s11_secondary_coefficients(fit,loaded,r$model,r$outcome,r$analysis_role)
        diag<-s11_fit_diagnostics(fit,d,loaded,r$model,r$outcome,r$analysis_role)
        jt<-s11_secondary_D1(fit,d,loaded,r$model,r$outcome,r$analysis_role)
        secondary_coef[[i]]<-ci;secondary_models[[i]]<-diag$summary
        secondary_cc[[i]]<-diag$crosschecks;secondary_pv[[i]]<-diag$per_pv
        if(!is.null(jt)) joint_parts[[length(joint_parts)+1L]]<-jt
        small<-list(model=r$model,outcome=r$outcome,
                    per_pv=lapply(fit$manual,function(x)list(beta=x$beta,U=x$U,pv=x$pv)),
                    pooled=fit$pooled,contains_student_rows=FALSE)
        secondary_pooled[[paste(r$model,r$outcome,sep='__')]]<-small
        write_checkpoint(sprintf('secondary_%02d_%s_%s.rds',i,r$model,r$outcome),
                         list(status='PARTIAL_NONAUTHORITATIVE_UNTIL_ALL_59_FITS_PASS',
                              source_MD5=as.list(before),coefficients=ci,
                              diagnostics=diag$summary,categorical_D1=jt,pooled=small))
        progress$status[[i]]<-'FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED'
        cat(sprintf('Script 11 secondary: %s / %s (%d of 41)\n',
                    r$model,r$outcome,i))
        rm(fit,d,ci,diag,jt,small)
      }
      index<-0L
      for(i in seq_len(nrow(paired_preflight))) {
        r<-paired_preflight[i,,drop=FALSE]
        cm<-s11_mask(loaded$bundle,r$reference_model,r$outcome) &
          s11_mask(loaded$bundle,r$secondary_model,r$outcome)
        s11_assert(sum(cm)==r$common_n,
                   'Paired common mask differs from reviewed preflight.')
        for(side in c('reference','secondary')) {
          mod<-if(side=='reference')r$reference_model else r$secondary_model
          x<-s11_common_frame(loaded,mod,r$outcome,cm)
          fit<-loaded$env08$stage2_p2_fit_ten_pvs(
            frame=x$frame,predictors=
              loaded$bundle$specifications$formulas[[mod]]$source_variables,
            domain=r$outcome,purpose='substantive',
            substantive_authorised=TRUE,independently_crosscheck=TRUE)
          ci<-s11_secondary_coefficients(fit,loaded,mod,r$outcome,
                                         paste0('common_sample_',side))
          ci$pair_id<-r$pair_id;ci$comparison_side<-side
          diag<-s11_fit_diagnostics(fit,x$frame,loaded,mod,r$outcome,
                                    paste0('common_sample_',side))
          dg<-diag$summary;dg$pair_id<-r$pair_id;dg$comparison_side<-side
          cc<-diag$crosschecks;cc$pair_id<-r$pair_id;cc$comparison_side<-side
          pd<-diag$per_pv;pd$pair_id<-r$pair_id;pd$comparison_side<-side
          index<-index+1L
          matched_coef[[index]]<-ci;matched_models[[index]]<-dg
          matched_cc[[index]]<-cc;matched_pv[[index]]<-pd
          key<-paste(r$pair_id,r$outcome,side,sep='__')
          small<-list(model=mod,outcome=r$outcome,pair_id=r$pair_id,
                      comparison_side=side,common_n=r$common_n,
                      per_pv=lapply(fit$manual,function(x)list(beta=x$beta,U=x$U,pv=x$pv)),
                      pooled=fit$pooled,contains_student_rows=FALSE)
          matched_pooled[[key]]<-small
          write_checkpoint(sprintf('matched_%02d_%s_%s_%s.rds',
                                   index,r$pair_id,r$outcome,side),
                           list(status='PARTIAL_NONAUTHORITATIVE_UNTIL_ALL_59_FITS_PASS',
                                source_MD5=as.list(before),coefficients=ci,
                                diagnostics=dg,pooled=small))
          where<-which(paired_progress$pair_id==r$pair_id &
                         paired_progress$outcome==r$outcome &
                         paired_progress$comparison_side==side)
          s11_assert(length(where)==1L,'Paired progress row missing.')
          paired_progress$status[where]<-'FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED'
          cat(sprintf('Script 11 matched: %s / %s / %s (%d of 18)\n',
                      r$pair_id,r$outcome,side,index))
          rm(x,fit,ci,diag,dg,cc,pd,small)
        }
      }
      secondary_coef<-do.call(rbind,secondary_coef)
      secondary_models<-do.call(rbind,secondary_models)
      secondary_cc<-do.call(rbind,secondary_cc)
      secondary_pv<-do.call(rbind,secondary_pv)
      matched_coef<-do.call(rbind,matched_coef)
      matched_models<-do.call(rbind,matched_models)
      matched_cc<-do.call(rbind,matched_cc)
      matched_pv<-do.call(rbind,matched_pv)
      joints<-if(length(joint_parts))do.call(rbind,joint_parts) else
        data.frame(model=character(),outcome=character(),
                   source_predictor=character(),numerator_df=integer(),
                   p_unadjusted=numeric(),independent_mitml_verified=logical())
      elig<-factors[factors$eligible_whole_factor_D1,,drop=FALSE]
      ex_key<-paste(elig$model,elig$outcome,elig$predictor,sep='||')
      ob_key<-paste(joints$model,joints$outcome,joints$source_predictor,sep='||')
      record('secondary_whole_factor_D1_tests_exact_and_verified',
             setequal(ex_key,ob_key) && !anyDuplicated(ob_key) &&
               identical(as.integer(elig$n_contrasts[match(ob_key,ex_key)]),
                         as.integer(joints$numerator_df)) &&
               all(joints$independent_mitml_verified),
             'All eligible categorical constructs get independent mitml D1 checks.')
      decomposition<-s11_matched_decomposition(
        ref$coefficients,secondary_coef,matched_coef,pairs)
      unmatched<-s11_unmatched_shared(secondary_coef,ref$coefficients,overlap)
      record('all_41_secondary_fits_410_per_PV_checks_complete',
             nrow(secondary_models)==41L && nrow(secondary_cc)==410L &&
               nrow(secondary_pv)==410L && length(secondary_pooled)==41L &&
               all(secondary_cc$coefficient_names_identical &
                     secondary_cc$beta_match & secondary_cc$full_covariance_match) &&
               all(progress$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED'),
             '41 source-locked specification fits are secondary exploratory evidence.')
      record('all_18_paired_fits_180_per_PV_checks_complete',
             nrow(matched_models)==18L && nrow(matched_cc)==180L &&
               nrow(matched_pv)==180L && length(matched_pooled)==18L &&
               all(matched_cc$coefficient_names_identical &
                     matched_cc$beta_match & matched_cc$full_covariance_match) &&
               all(paired_progress$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED'),
             'Nine exactly matched samples, both model members fitted on each.')
      record('all_59_aggregate_only_non_authoritative_checkpoints_present',
             length(list.files(checkpoints,pattern='\\.rds$'))==59L &&
               all(vapply(c(secondary_pooled,matched_pooled),function(x)
                 identical(x$contains_student_rows,FALSE) &&
                   length(x$per_pv)==10L && !is.null(x$pooled$T),logical(1))),
             '59 aggregate-only checkpoints; never reuse from failed runs.')
      record('descriptive_matched_sample_accounting_identity',
             nrow(decomposition)>0L &&
               all(abs(decomposition$identity_remainder)<1e-8) &&
               nrow(unmatched)>0L,
             'No joint inferential test or causal claim about coefficient differences.')
    }
    TRUE
  },warning=function(w) {
    warnings_seen<<-c(warnings_seen,conditionMessage(w))
    invokeRestart('muffleWarning')
  }),error=function(e){error_message<<-conditionMessage(e);FALSE})
  if(!is.null(before)) {
    exist<-file.exists(paths)
    after<-vapply(paths,function(x)if(file.exists(x))s11_md5(x)
                  else NA_character_,character(1))
    resolved_after<-vapply(paths,function(x)
      if(file.exists(x))normalizePath(x,winslash='/',mustWork=TRUE)
      else NA_character_,character(1))
    manifest<-data.frame(role=names(paths),path=unname(paths),
                         resolved_before=unname(resolved_before),
                         resolved_after=unname(resolved_after),
                         md5_before=unname(before),md5_after=unname(after),
                         unchanged=unname(exist & resolved_after==resolved_before & before==after),
                         stringsAsFactors=FALSE)
    tryCatch(record('all_protected_source_paths_hashes_unchanged',
                    all(manifest$unchanged),
                    paste(manifest$role[!manifest$unchanged],collapse=', ')),
             error=function(e){success<<-FALSE;error_message<<-conditionMessage(e)})
  }
  if(length(warnings_seen)) {
    checks[[length(checks)+1L]]<-data.frame(check='unexpected_runtime_warnings',
                                            status='FAIL',note=paste(unique(warnings_seen),collapse=' | '))
    success<-FALSE
  }
  tab<-if(length(checks))do.call(rbind,checks) else
    data.frame(check=character(),status=character(),note=character())
  if(!isTRUE(success) && !any(tab$status=='FAIL'))
    tab<-rbind(tab,data.frame(check='UNCAUGHT_ERROR',status='FAIL',
                              note=error_message))
  save_csv(tab,'01_SCRIPT11_IMPLEMENTATION_CHECKS.csv')
  if(!is.null(manifest))save_csv(manifest,'02_PROTECTED_SOURCE_MANIFEST.csv')
  if(!is.null(plan))save_csv(plan,'15_LOCKED_SECONDARY_41_MODEL_PLAN.csv')
  if(!is.null(preflight))save_csv(preflight,'03_SECONDARY_41_MODEL_PREFLIGHT_NOT_ESTIMATES.csv')
  if(!is.null(paired_preflight))
    save_csv(paired_preflight,'04_NINE_PAIR_PREFLIGHT_NOT_ESTIMATES.csv')
  if(!is.null(overlap))save_csv(overlap,'16_ALL_123_SAMPLE_OVERLAPS.csv')
  if(!is.null(selection))save_csv(selection$rows,'06_ESCS_GENDER_SELECTION_AND_WEIGHTED_RETENTION.csv')
  if(!is.null(factors))save_csv(factors,'26_SECONDARY_WHOLE_FACTOR_D1_INVENTORY_NOT_TESTS.csv')
  if(!is.null(factor_support))save_csv(factor_support,'05_FACTOR_SCHOOL_REPLICATE_SUPPORT_REVIEW.csv')
  if(!is.null(measurement)) {
    save_csv(measurement$crosswalk,'24_SECONDARY_MEASUREMENT_GOVERNANCE_CROSSWALK.csv')
    save_csv(measurement$review,'25_SECONDARY_MEASUREMENT_REVIEW_FLAGS.csv')
    save_csv(loaded$env10$s10_downstream_measurement_handoff(measurement),
             '27_DOWNSTREAM_SENSITIVITY_MODERATION_HLM_HANDOFF.csv')
  }
  if(!is.null(ref))save_csv(ref$summary,'21_SCRIPT10_PRIMARY_REFERENCE_LOCK.csv')
  if(!is.null(flag_table))save_csv(flag_table,'23_PREFLIGHT_REVIEW_FLAGS.csv')
  if(!is.null(progress))save_csv(progress,'07_SECONDARY_FIT_PROGRESS.csv')
  if(!is.null(paired_progress))save_csv(paired_progress,'22_PAIRED_FIT_PROGRESS.csv')
  if(length(warnings_seen))writeLines(unique(warnings_seen),
                                      file.path(outdir,'28_RUNTIME_WARNINGS_REVIEW.txt'))
  good<-isTRUE(success) && nrow(tab)>0L && all(tab$status=='PASS') &&
    !is.null(manifest) && all(manifest$unchanged) &&
    !is.null(preflight) && nrow(preflight)==41L &&
    !is.null(paired_preflight) && nrow(paired_preflight)==9L &&
    !is.na(nflags) && length(warnings_seen)==0L
  status<-if(!good)'FAIL_OR_INCOMPLETE_NOT_FOR_INTERPRETATION' else
    if(mode=='preflight') {
      if(nflags>0L)'PASS_SCRIPT11_PREFLIGHT_WITH_FLAGS_NO_ESTIMATES' else
        'PASS_SCRIPT11_PREFLIGHT_ONLY_NO_ESTIMATES'
    } else 'PASS_SCRIPT11_SECONDARY_ESTIMATION_REVIEW_PENDING'
  if(good && mode=='estimate') {
    save_csv(secondary_coef,'06_SECONDARY_COEFFICIENTS_EXPLORATORY_UNADJUSTED.csv')
    save_csv(joints,'29_SECONDARY_WHOLE_FACTOR_D1_EXPLORATORY_UNADJUSTED.csv')
    save_csv(secondary_models,'08_SECONDARY_MODEL_DIAGNOSTICS_REVIEW_GATED.csv')
    save_csv(secondary_cc,'09_ALL_410_SECONDARY_PV_COVARIANCE_CROSSCHECKS.csv')
    save_csv(secondary_pv,'10_ALL_410_SECONDARY_PV_DESCRIPTIVE_DIAGNOSTICS.csv')
    save_csv(matched_coef,'11_MATCHED_SAMPLE_COEFFICIENTS_DESCRIPTIVE.csv')
    save_csv(matched_models,'17_MATCHED_SAMPLE_MODEL_DIAGNOSTICS.csv')
    save_csv(matched_cc,'18_ALL_180_MATCHED_PV_COVARIANCE_CROSSCHECKS.csv')
    save_csv(matched_pv,'19_ALL_180_MATCHED_PV_DESCRIPTIVE_DIAGNOSTICS.csv')
    save_csv(decomposition,'20_EXACT_MATCHED_SAMPLE_COEFFICIENT_ACCOUNTING.csv')
    save_csv(unmatched,'30_UNMATCHED_SHARED_TERM_DESCRIPTIVE_SCREEN.csv')
    save_csv(policy,'31_RESEARCHER_SIGNED_SECONDARY_POLICY_READ_ONLY_COPY.csv')
    save_rds_atomic(list(secondary=secondary_pooled,matched=matched_pooled,
                         contains_student_rows=FALSE),
                    '32_SECONDARY_AND_MATCHED_POOLED_COVARIANCES_NO_STUDENT_ROWS.rds')
  }
  # Immutable source-bound handoff: preflight NEVER authorises substantive
  # estimation. Estimation handoff remains publication-review-pending.
  if(good) {
    handoff_name<-if(mode=='preflight')
      '12_SCRIPT11_PREFLIGHT_HANDOFF_NOT_AUTHORISED.rds' else
        '33_SCRIPT11_ESTIMATION_HANDOFF_REVIEW_PENDING.rds'
    handoff_path<-file.path(outdir,handoff_name)
    ok<-tryCatch({
      h<-list(version='script11_v2_0_1',status=status,mode=mode,
              run_dir=outdir,script08_run=runs$script08,
              script09_run=runs$script09,script10_run=runs$script10,
              script10_estimation_handoff_md5=s11_md5(paths[['Script10_handoff']]),
              source_MD5=as.list(before),source_resolved_paths=as.list(resolved_before),
              expected_secondary_frames=41L,expected_paired_fits=18L,
              approved_secondary_model_count=15L,
              review_flags_n=nflags,
              secondary_plan_md5=s11_md5(file.path(outdir,
                                                   '03_SECONDARY_41_MODEL_PREFLIGHT_NOT_ESTIMATES.csv')),
              pair_plan_md5=s11_md5(file.path(outdir,
                                              '04_NINE_PAIR_PREFLIGHT_NOT_ESTIMATES.csv')),
              governance_md5=s11_md5(file.path(outdir,
                                               '24_SECONDARY_MEASUREMENT_GOVERNANCE_CROSSWALK.csv')),
              substantive_models_estimated=identical(mode,'estimate'),
              matched_sensitivity_models_estimated=identical(mode,'estimate'),
              Script10_48_and_9_hypothesis_families_unchanged=TRUE,
              secondary_exploratory_not_new_primary_FDR_family=TRUE,
              descriptive_matched_contrasts_not_inferential_tests=TRUE,
              nonnested_paired_comparisons_if_any_are_descriptive_only=TRUE,
              strict_nested_pair_outcomes_n=as.integer(sum(paired_preflight$strict_nested_extension)),
              nonnested_pair_outcomes_n=as.integer(sum(!paired_preflight$strict_nested_extension)),
              all_ten_PV=TRUE,all_80_FayBRR=TRUE,
              new_HLM_moderation_or_causal_inference_authorised=FALSE,
              publication_ready=FALSE,
              Script10_inherited_test_status_metadata_note=ref$metadata_anomaly,
              signed_secondary_review_md5=if(mode=='estimate')s11_md5(approval_csv)
              else NA_character_,
              source_student_rows_exported=FALSE,
              review_required=c('Inspect secondary coefficient and D1 inventories',
                                'Evaluate complete-case sample shifts and school/weight coverage',
                                'Review source-validity, functional-form, category support and influence',
                                'Review full-covariance checks, pooled diagnostics and unstable fits',
                                'Keep unmatched changes and matched algebraic accounting descriptive',
                                'Do not use nested-block significance tests for any nonnested G07 pair',
                                'Never add exploratory tests to primary 48 or secondary U1 nine',
                                'Evaluate alternative ICT and school-capacity constructs separately',
                                'Moderation/HLM require distinct model design and weighting approval'))
      save_rds_atomic(h,handoff_name)
      rb<-readRDS(handoff_path)
      s11_assert(identical(rb$version,'script11_v2_0_1') &&
                   identical(rb$status,status) &&
                   identical(rb$source_MD5,as.list(before)) &&
                   identical(rb$publication_ready,FALSE) &&
                   identical(rb$substantive_models_estimated,mode=='estimate') &&
                   identical(rb$source_student_rows_exported,FALSE),
                 'Script 11 handoff readback failed.')
      TRUE
    },error=function(e) {
      error_message<<-conditionMessage(e)
      if(file.exists(handoff_path))unlink(handoff_path)
      FALSE
    })
    tab<-rbind(tab,data.frame(check='final_source_bound_handoff_readback',
                              status=if(ok)'PASS' else 'FAIL',
                              note=if(ok)'Handoff readback source/status/approval boundaries intact'
                              else error_message,stringsAsFactors=FALSE))
    save_csv(tab,'01_SCRIPT11_IMPLEMENTATION_CHECKS.csv')
    if(!ok) {
      good<-FALSE
      status<-'FAIL_OR_INCOMPLETE_NOT_FOR_INTERPRETATION'
    }
    if(good && mode=='preflight') {
      template<-s11_review_template(outdir,s11_md5(handoff_path),
                                    s11_md5(paths[['Script10_handoff']]),
                                    s11_md5(paths[['Working_blocks_register']]),nflags)
      save_csv(template,'34_SCRIPT11_RESEARCHER_POLICY_TEMPLATE_EDIT_COPY.csv')
    }
  }
  duration<-round(as.numeric(difftime(Sys.time(),started,units='secs')),1)
  notes<-c('PISA 2022 THAILAND — STAGE 2 SCRIPT 11 v2.0',
           paste('MODE:',mode),paste('STATUS:',status),paste('OUTPUT:',outdir),
           paste('PASS:',sum(tab$status=='PASS'),'FAIL:',sum(tab$status=='FAIL')),
           paste('Approved v2.4 secondary preflights:',if(is.null(preflight))0L else nrow(preflight),'of 41'),
           paste('Matched sample pair/outcome preflights:',if(is.null(paired_preflight))0L else nrow(paired_preflight),'of 9'),
           paste('Strictly nested pair/outcomes (descriptive only):',
                 if(is.null(paired_preflight))'UNKNOWN' else sum(paired_preflight$strict_nested_extension)),
           paste('Overlapping nonnested pair/outcomes (descriptive only):',
                 if(is.null(paired_preflight))'UNKNOWN' else sum(!paired_preflight$strict_nested_extension)),
           paste('Secondary fits:',if(is.data.frame(progress))
             sum(progress$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED') else 0L,'of 41'),
           paste('Matched paired fits:',if(is.data.frame(paired_progress))
             sum(paired_progress$status=='FIT_10PV_BRR80_INDEPENDENTLY_CROSSCHECKED') else 0L,'of 18'),
           paste('Support review flags:',nflags),
           'Current Script10 numerical references: 48 primary and 9 U1 hypotheses, UNCHANGED.',
           'Original Script10 actual-test CSV inherits a misleading prefit status label; fitted p-values verified.',
           'New Script11 test p-values are exploratory and do not define a primary FDR family.',
           'No student rows/IDs/residual vectors in outputs. Failed-run checkpoints are non-authoritative.',
           'No HLM, moderator discovery, causal claims, imputation, winsorisation or automatic model selection.',
           'All output remains researcher-review-gated; not publication-ready.',
           paste('WARNINGS:',length(warnings_seen)),
           paste('ELAPSED_SECONDS:',duration),
           if(nzchar(error_message))paste('ERROR:',error_message) else 'ERROR: none')
  writeLines(notes,file.path(outdir,'13_RUN_SUMMARY_AND_LIMITS.txt'))
  writeLines(capture.output(utils::sessionInfo()),
             file.path(outdir,'14_R_SESSION_INFO.txt'))
  cat(paste(notes,collapse='\n'),'\n')
  if(!good) stop('Script 11 failed or is incomplete. Inspect: ',outdir,call.=FALSE)
  invisible(list(status=status,mode=mode,output_dir=outdir,
                 checks=tab,preflight=preflight,pair_preflight=paired_preflight,
                 review_flags_n=nflags,script10_reference=ref$summary))
}

# Deliberately NO automatic execution when this file is sourced.
