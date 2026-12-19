# College Football Bowl Prediction HUB
# Stage 9A - read-only, manifest-pinned INITIAL Shiny snapshot loader.
# No network, mutable registries, model fitting or result scoring.
# This v1 contract intentionally accepts only the initial, unscored snapshot.
local({
  contract <- c(
    snapshot_summary=1L, initial_forecasts=37L, elo_benchmark=37L,
    event_index=47L, conditional_cfp_registry=7L, outside_target=3L,
    matchup_baseline_features=37L, contest_picks=31L, contest_summary=1L,
    cfp_recommended_bracket=11L, cfp_elo_only_bracket=11L,
    cfp_advancement=24L, cfp_matchup_probabilities=132L, cfp_seeds=12L,
    cfp_nodes=11L, head_to_head_inputs=74L, conditional_event_inputs=7L,
    advancement_inputs=96L, evaluation_cohorts=9L, evaluation_policy=25L,
    release_timing=2L, model_decision=1L, model_registry=2L,
    retrospective_metrics=10L, retrospective_reliability=100L,
    retrospective_confidence=50L, model_review_policy=15L,
    result_observations=0L, head_to_head_score_candidates=0L,
    contest_score_candidates=0L, conditional_event_score_candidates=0L,
    advancement_score_candidates=0L, championship_tiebreaker_candidates=0L,
    head_to_head_evaluation_schema=0L, prospective_metrics_schema=0L,
    calibration_schema=0L)
  list(
    version="1.0.0",
    contract=contract,
    load=function(bundle_dir, expected_manifest_sha256) {
      fail <- function(x) stop("Shiny snapshot refused: ",x,call.=FALSE)
      if(!requireNamespace("digest",quietly=TRUE)) fail("digest package unavailable")
      if(length(expected_manifest_sha256)!=1L || is.na(expected_manifest_sha256) ||
         !grepl("^[0-9a-f]{64}$", expected_manifest_sha256))
        fail("an explicit accepted manifest SHA-256 is required")
      if(length(bundle_dir)!=1L || !dir.exists(bundle_dir)) fail("bundle directory not found")
      bundle_dir <- normalizePath(bundle_dir,winslash="/",mustWork=TRUE)
      sha <- function(p) digest::digest(file=p,algo="sha256",serialize=FALSE)
      mp <- file.path(bundle_dir,"snapshot_manifest.csv")
      if(!file.exists(mp)||!identical(sha(mp),expected_manifest_sha256)) fail("manifest SHA-256 mismatch")
      m <- utils::read.csv(mp,colClasses="character",check.names=FALSE,stringsAsFactors=FALSE)
      if(!identical(names(m),c("table_name","file","rows","columns","bytes","sha256"))||
         anyNA(m)||anyDuplicated(m$table_name)||anyDuplicated(m$file)||
         !identical(m$table_name,names(contract))||
         !identical(m$file,paste0(names(contract),".rds"))||
         !identical(suppressWarnings(as.integer(m$rows)),unname(contract))||
         !all(grepl("^[0-9a-f]{64}$",m$sha256))) fail("manifest contract mismatch")
      # Finder metadata may exist, but is not a payload or part of deployment.
      # Reject any additional files, including hidden files other than .DS_Store.
      inv <- list.files(bundle_dir,all.files=TRUE,no..=TRUE,recursive=TRUE,
                        include.dirs=TRUE)
      inv <- inv[inv!=".DS_Store"]
      if(!setequal(inv,c("snapshot_manifest.csv",m$file))) fail("unexpected or missing bundle entries")
      paths <- file.path(bundle_dir,m$file)
      if(!all(file.exists(paths))||any(dir.exists(paths))||
         !identical(unname(normalizePath(paths,winslash="/",mustWork=TRUE)),unname(paths)))
        fail("payload path escapes bundle or is not an ordinary file")
      sizes <- suppressWarnings(as.numeric(m$bytes))
      if(!all(is.finite(sizes)&sizes>0)||!all(file.info(paths)$size==sizes)||
         !all(unname(vapply(paths,sha,character(1)))==m$sha256))
        fail("payload hash or byte size mismatch")
      # ALL hashes are checked before any RDS payload is deserialized.
      out <- stats::setNames(lapply(paths,readRDS),m$table_name)
      for(i in seq_along(out)) {
        z <- out[[i]]
        if(!is.data.frame(z)||anyDuplicated(names(z))||
           nrow(z)!=contract[i]||ncol(z)!=as.integer(m$columns[i])||
           !all(vapply(z,function(x) is.atomic(x)&&is.null(dim(x)),logical(1))))
          fail(paste("invalid table",m$table_name[i]))
      }
      s <- out$snapshot_summary
      if(!all(c("snapshot_type","real_results","real_forecasts_scored","real_contest_scores",
                "stage_07b_final_phase_accepted")%in%names(s))||
         !identical(s$snapshot_type,"INITIAL_UNSCORED")||
         !isTRUE(s$real_results==0L&&s$real_forecasts_scored==0L&&
                 s$real_contest_scores==0L&&!s$stage_07b_final_phase_accepted))
        fail("unexpected initial snapshot status")
      out
    })
})
