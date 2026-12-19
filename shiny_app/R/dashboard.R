# College Football Bowl Prediction HUB
# Stage 9B | UI, presentation-only transforms, and server.
# Initial accepted Stage 9A snapshot only. No result acquisition or scoring.
# The app never invokes a model, runs a simulation, or changes an archived pick.
local({
  version <- "1.0.0"
  snapshot_run <- "run_20261218T164635Z_6142"
  snapshot_sha <- "5ff130bee178eedd203e8780d182f7e9f77a4163bb1527660c2de75df9c57335"
  loader_sha <- "4fc2602b84f413e1ed14b5e81dbbab29b02f4632583eb78cb107ee41c7f9fa8b"
  deps <- c("shiny","bslib","htmltools","DT","plotly","digest")
  tab_names <- c("Overview","Bowl Predictions","Matchup Explorer","CFP Bracket & Simulation",
    "Contest Tracker","Prediction Performance","Model Development","Methodology & Integrity")
  tab_keys <- c("overview","bowls","matchups","cfp","contest","performance","development","methodology")
  orange <- "#B64B13"; blue <- "#365D83"; navy <- "#14253B"; muted <- "#5D6E81"
  h <- htmltools::tags
  div <- h$div
  span <- h$span
  strong <- h$strong
  fail <- function(x) stop("Stage 9B dashboard: ",x,call.=FALSE)
  sha <- function(p) digest::digest(file=p,algo="sha256",serialize=FALSE)
  installed <- function() deps[vapply(deps,requireNamespace,logical(1),quietly=TRUE)]
  load_snapshot <- function(app_dir=".") {
    if(!setequal(installed(),deps)) fail(paste("missing packages",paste(setdiff(deps,installed()),collapse=", ")))
    app_dir <- normalizePath(app_dir,winslash="/",mustWork=TRUE)
    loader_path <- file.path(app_dir,"R","shiny_data_loader.R")
    if(!file.exists(loader_path)||!identical(sha(loader_path),loader_sha)) fail("accepted loader SHA-256 mismatch")
    loader <- source(loader_path,local=new.env(parent=baseenv()))$value
    if(!is.list(loader)||!identical(loader$version,"1.0.0")) fail("loader contract version mismatch")
    d <- loader$load(file.path(app_dir,"data",snapshot_run),snapshot_sha)
    if(!identical(d$snapshot_summary$run_id,snapshot_run)||
      !identical(d$snapshot_summary$snapshot_type,"INITIAL_UNSCORED"))
      fail("not the accepted initial snapshot")
    d
  }
  pct <- function(x,digits=1L) ifelse(is.finite(x),paste0(formatC(100*x,format="f",digits=digits),"%"),"Not available")
  fmt <- function(x,digits=3L) ifelse(is.finite(x),formatC(x,format="f",digits=digits),"Not available")
  integer_text <- function(x) format(x,big.mark=",",scientific=FALSE,trim=TRUE)
  human <- function(x) {
    x <- gsub("_"," ",as.character(x),fixed=TRUE)
    tools::toTitleCase(tolower(x))
  }
  utc_posix <- function(x) as.POSIXct(strptime(as.character(x),"%Y-%m-%dT%H:%M:%OSZ",tz="UTC"),tz="UTC")
  date_text <- function(x,tz="America/New_York") {
    t <- utc_posix(x)
    v <- format(t,"%b %d, %Y %I:%M %p %Z",tz=tz)
    v[is.na(t)] <- "Not available"
    v
  }
  exact_row <- function(d,key,value) {
    k <- which(!is.na(d[[key]]) & d[[key]]==value)
    if(length(k)!=1L) fail(paste("expected exactly one",key,value))
    d[k,,drop=FALSE]
  }
  one_of <- function(x,values,default=values[1L]) {
    if(length(x)==1L&&!is.na(x)&&x%in%values) x else default
  }
  methods <- c("HYBRID","ELO_ONLY")
  method_label <- function(x) ifelse(x=="HYBRID","Ridge first round + frozen Elo later","Frozen Elo throughout")
  round_labels <- c("First round","Quarterfinals","Semifinals","Championship")
  scope_choices <- c("All 2024-25 games"="pooled","2024 season"="2024","2025 season"="2025",
    "Regular season"="regular_season","Postseason"="postseason")
  milestone_choices <- c("Win championship"="champion","Reach championship"="reach_final",
    "Reach semifinals"="reach_semifinal","Reach quarterfinals"="reach_quarterfinal")

  # Exact order and names from the Stage 9A presentation contract.
  feature_dictionary <- data.frame(
    feature=c("elo_diff","win_pct_diff","avg_points_scored_diff","avg_points_allowed_diff",
      "avg_scoring_margin_diff","recent_3_margin_diff","recent_5_margin_diff","avg_opponent_elo_diff",
      "games_played_diff","rest_days_diff","passing_yards_per_attempt_diff","rushing_yards_per_attempt_diff",
      "passing_yards_allowed_per_attempt_diff","rushing_yards_allowed_per_attempt_diff",
      "third_down_conversion_rate_diff","third_down_allowed_rate_diff","turnovers_committed_per_game_diff",
      "turnovers_forced_per_game_diff","venue_advantage","elo_diff_postseason"),
    label=c("Elo rating","Win percentage","Points scored / game","Points allowed / game",
      "Scoring margin / game","Last 3 games: margin","Last 5 games: margin","Average opponent Elo",
      "Games played","Rest days","Passing yards / attempt","Rushing yards / attempt",
      "Passing yards allowed / attempt","Rushing yards allowed / attempt",
      "Third-down conversion rate","Third-down allowed rate","Turnovers committed / game",
      "Turnovers forced / game","Venue advantage (encoded)","Elo × postseason indicator"),
    group=c("Rating & record","Rating & record","Scoring","Scoring","Scoring","Recent form","Recent form",
      "Rating & record","Rating & record","Recent form","Offense","Offense","Defense","Defense",
      "Offense","Defense","Turnovers","Turnovers","Context","Context"),
    unit=c("Elo points","stored rate","points","points","points","points","points","Elo points","games",
      "days","yards","yards","yards","yards","stored rate","stored rate",
      "turnovers","turnovers","encoded","interaction"),
    scale=rep(1,20),
    stringsAsFactors=FALSE)
  # Rate differences are displayed in their stored units without inferring
  # source scaling or transforming the frozen inputs.
  # No feature contribution or coefficient is calculated.
  prepare_views <- function(d) {
    f <- d$initial_forecasts
    e <- d$elo_benchmark
    k <- match(f$event_id,e$event_id)
    if(anyNA(k)||!identical(as.character(e$team_a_id[k]),as.character(f$team_a_id))||
       !identical(as.character(e$team_b_id[k]),as.character(f$team_b_id)))
      fail("benchmark orientation mismatch")
    if(!all(feature_dictionary$feature%in%names(d$matchup_baseline_features)))
      fail("baseline feature contract mismatch")
    if(!identical(as.character(d$matchup_baseline_features$event_id),as.character(f$event_id)))
      fail("baseline event order mismatch")
    p <- f$team_a_win_probability
    ea <- e$public_team_a_probability[k]
    is_a <- f$predicted_winner_id==f$team_a_id
    tied <- ea==.5
    elo_pick <- ifelse(tied,"No preference (50/50)",ifelse(ea>.5,f$team_a_name,f$team_b_name))
    bowl <- data.frame(event_id=f$event_id,event=f$event_name,
      kickoff_utc=f$scheduled_kickoff_at_release_utc,
      kickoff=date_text(f$scheduled_kickoff_at_release_utc),
      team_a=f$team_a_name,team_b=f$team_b_name,ridge_team_a=p,
      ridge_pick=f$predicted_winner,ridge_pick_probability=f$confidence,
      elo_team_a=ea,elo_pick=elo_pick,
      elo_for_ridge_pick=ifelse(is_a,ea,1-ea),
      agreement=ifelse(tied,"Tie",ifelse(f$production_elo_winner_agreement,"Agree","Disagree")),
      in_contest=f$event_id%in%d$contest_picks$event_id,
      is_cfp=f$event_id%in%d$cfp_nodes$event_id[d$cfp_nodes$round==1L],
      stringsAsFactors=FALSE)
    if(nrow(bowl)!=37L||anyDuplicated(bowl$event_id)||sum(bowl$in_contest)!=24L||sum(bowl$is_cfp)!=4L)
      fail("initial forecast / contest population mismatch")
    if(!isTRUE(sum(f$production_elo_winner_agreement)==24L)) fail("frozen agreement mismatch")
    contest <- d$contest_picks
    if(nrow(contest)!=31L||!identical(sort(as.integer(contest$confidence_points)),1:31)||
       sum(contest$confidence_points)!=496L||
       sum(contest$matchup_confirmed_at_preparation)!=24L)
      fail("fixed contest entry mismatch")
    if(nrow(d$result_observations)!=0L||nrow(d$prospective_metrics_schema)!=0L||
       any(d$evaluation_cohorts$scored_units!=0L))
      fail("this initial dashboard cannot display a result-bearing snapshot")
    list(bowls=bowl,contest=contest,
      first=f[order(utc_posix(f$scheduled_kickoff_at_release_utc),f$event_id),,drop=FALSE],
      feature_dictionary=feature_dictionary)
  }
  filter_bowls <- function(v,scope="all",agreement="all",min_confidence=50) {
    z <- v$bowls
    scope <- one_of(scope,c("all","contest","noncontest","cfp","noncfp"))
    agreement <- one_of(agreement,c("all","Agree","Disagree","Tie"))
    if(length(min_confidence)!=1L||!is.finite(min_confidence)) min_confidence <- 50
    min_confidence <- max(50,min(100,min_confidence))
    keep <- switch(scope,all=rep(TRUE,nrow(z)),contest=z$in_contest,noncontest=!z$in_contest,
      cfp=z$is_cfp,noncfp=!z$is_cfp)
    keep <- keep & z$ridge_pick_probability*100+1e-9>=min_confidence
    if(agreement!="all") keep <- keep & z$agreement==agreement
    z <- z[keep,,drop=FALSE]
    z[order(utc_posix(z$kickoff_utc),z$event_id),,drop=FALSE]
  }
  matchup_features <- function(d,event_id,group="All features") {
    m <- exact_row(d$matchup_baseline_features,"event_id",event_id)
    q <- feature_dictionary
    q$stored_value <- vapply(q$feature,function(n) as.numeric(m[[n]][1L]),numeric(1))
    q$display_value <- q$stored_value*q$scale
    if(group!="All features") q <- q[q$group==group,,drop=FALSE]
    q
  }
  selected_path <- function(d,method) {
    method <- one_of(method,methods)
    z <- if(method=="HYBRID") d$cfp_recommended_bracket else d$cfp_elo_only_bracket
    n <- d$cfp_nodes
    if(!identical(as.character(z$event_id),as.character(n$event_id))||
      !identical(as.integer(z$round),as.integer(n$round))) fail("CFP node alignment mismatch")
    if(nrow(z)!=11L||!all(z$method==method)) fail("invalid path")
    # The source indices are frozen topological node positions; negative
    # indices denote original seeds. Neither path is recomputed.
    for(i in seq_len(nrow(n))) {
      for(src in c(n$source_a[i],n$source_b[i])) {
        if(is.na(src)||src==0L||src>=i||src< -12L) fail("invalid CFP feeder")
      }
    }
    z
  }
  selected_advancement <- function(d,method) {
    method <- one_of(method,methods)
    z <- d$cfp_advancement[d$cfp_advancement$method==method,,drop=FALSE]
    if(nrow(z)!=12L||!identical(sort(as.integer(z$seed)),1:12)) fail("CFP advancement scope mismatch")
    z[order(z$seed),,drop=FALSE]
  }
  selected_pairs <- function(d,method,event_id) {
    z <- d$cfp_matchup_probabilities
    z <- z[z$method==one_of(method,methods)&z$event_id==event_id,,drop=FALSE]
    if(!nrow(z)||abs(sum(z$matchup_probability)-1)>1e-9) fail("CFP matchup probability mass mismatch")
    z[order(-z$matchup_probability,z$seed_a,z$seed_b),,drop=FALSE]
  }
  filter_contest <- function(v,scope="all",sort_by="confidence") {
    z <- v$contest
    scope <- one_of(scope,c("all","confirmed","conditional"))
    if(scope=="confirmed") z <- z[z$matchup_confirmed_at_preparation,,drop=FALSE]
    if(scope=="conditional") z <- z[!z$matchup_confirmed_at_preparation,,drop=FALSE]
    if(identical(sort_by,"order")) z[order(z$contest_order),,drop=FALSE] else
      z[order(-z$confidence_points),,drop=FALSE]
  }
  model_label <- function(d,id) {
    r <- d$model_registry
    baseline <- r$evaluation_reference_model[r$eligible_for_separately_authorized_forecasting]
    research <- r$evaluation_reference_model[!r$eligible_for_separately_authorized_forecasting]
    ifelse(id%in%baseline,"Expanded ridge benchmark",
      ifelse(id%in%research,"Advanced efficiency research",as.character(id)))
  }
  historical_metrics <- function(d,scope) {
    z <- d$retrospective_metrics
    z <- z[z$scope==one_of(scope,unname(scope_choices)),,drop=FALSE]
    if(nrow(z)!=2L||!all(z$evaluation_type=="RETROSPECTIVE_COMPARISON_NOT_UNTOUCHED_HOLDOUT"))
      fail("historical comparison scope mismatch")
    z$label <- model_label(d,z$model_id)
    z
  }
  historical_bins <- function(d,scope,kind="reliability") {
    z <- if(kind=="confidence") d$retrospective_confidence else d$retrospective_reliability
    z <- z[z$scope==one_of(scope,unname(scope_choices)) & z$games>0 &
      is.finite(z$mean_probability_or_confidence)&is.finite(z$observed_rate),,drop=FALSE]
    z$label <- model_label(d,z$model_id)
    z
  }

  # Reusable accessible layout elements. No remote images/fonts, custom JS
  # fetches, external widget resources, or injected unescaped data.
  metric <- function(label,value,detail=NULL,tone="") {
    div(class=paste("metric-card",tone),div(class="metric-label",label),
      div(class="metric-value",value),if(!is.null(detail)) div(class="metric-detail",detail))
  }
  metric_grid <- function(...) div(class="metric-grid",...)
  panel <- function(title,...,description=NULL,class="") {
    div(class=paste("hub-panel",class),h$h2(title,class="panel-title"),
      if(!is.null(description)) h$p(class="panel-description",description),...)
  }
  panel_header <- function(title,description) div(class="page-intro",h$h1(title),h$p(description))
  cols <- function(...,layout="two") div(class=paste("hub-columns",layout),...)
  callout <- function(title,body,tone="note") div(class=paste("hub-callout",tone),
    strong(title),h$p(body))
  status_badge <- function(text,kind="pending") span(class=paste("status-chip",kind),text)
  empty_state <- function(title,description) div(class="empty-state",span(class="empty-mark","—"),
    h$h3(title),h$p(description))
  probability_bar <- function(label,value,detail=NULL) {
    value <- if(is.finite(value)) max(0,min(1,value)) else NA_real_
    div(class="prob-row",div(class="prob-label",span(label),strong(pct(value,1))),
      div(class="prob-track",role="img",`aria-label`=paste(label,pct(value)),
        div(class="prob-fill",style=paste0("width:",if(is.na(value)) 0 else 100*value,"%"))),
      if(!is.null(detail)) div(class="tiny-muted",detail))
  }

  # DT uses locally bundled dependencies. All data strings are escaped,
  # probabilities remain numeric for native sorting, and no table is editable.
  dt <- function(z,percent=character(),round=character(),digits=3L,page=10L,search=TRUE) {
    stopifnot(is.data.frame(z))
    w <- DT::datatable(z,rownames=FALSE,escape=TRUE,selection="none",editable=FALSE,
      class="compact stripe hover",
      options=list(pageLength=page,lengthChange=FALSE,searching=search,scrollX=TRUE,
        autoWidth=FALSE,order=list(),dom=if(search) "ftip" else "tip",
        language=list(emptyTable="No records match this selection",zeroRecords="No records match your filters",
          search="Search table:",info="Showing _START_–_END_ of _TOTAL_",infoEmpty="No rows")))
    if(length(percent)) w <- DT::formatPercentage(w,columns=percent,digits=1)
    if(length(round)) w <- DT::formatRound(w,columns=round,digits=digits)
    w
  }
  plot_base <- function(p,xaxis=list(),yaxis=list(),margin=list(l=56,r=18,t=16,b=52),legend=TRUE) {
    p <- plotly::layout(p,paper_bgcolor="#FFFFFF",plot_bgcolor="#FFFFFF",
      font=list(family="Arial, sans-serif",size=12,color=navy),
      xaxis=utils::modifyList(list(automargin=TRUE,gridcolor="#E6EBF1",zerolinecolor="#B8C6D5"),xaxis),
      yaxis=utils::modifyList(list(automargin=TRUE,gridcolor="#E6EBF1",zerolinecolor="#B8C6D5"),yaxis),
      margin=margin,showlegend=legend,
      legend=list(orientation="h",x=0,y=-0.2))
    plotly::config(p,displaylogo=FALSE,displayModeBar=FALSE,responsive=TRUE)
  }
  probability_plot <- function(f) {
    teams <- c(f$team_a_name,f$team_b_name)
    a <- c(f$team_a_win_probability,f$team_b_win_probability)
    e <- c(f$tuned_elo_team_a_probability,f$tuned_elo_team_b_probability)
    p <- plotly::plot_ly(x=teams,y=a,type="bar",name="Production ridge",
      marker=list(color=orange),text=pct(a),textposition="auto",
      hovertemplate="%{x}<br>Production ridge: %{y:.1%}<extra></extra>")
    p <- plotly::add_bars(p,x=teams,y=e,name="Public tuned Elo",
      marker=list(color=blue),text=pct(e),textposition="auto",
      hovertemplate="%{x}<br>Public tuned Elo: %{y:.1%}<extra></extra>")
    p <- plotly::layout(p,barmode="group")
    plot_base(p,list(title="",type="category"),list(title="Win probability",tickformat=".0%",range=c(0,1.08)),
      margin=list(l=60,r=16,b=85,t=12))
  }
  advancement_plot <- function(z,milestone) {
    milestone <- one_of(milestone,unname(milestone_choices),"champion")
    k <- order(z[[milestone]],z$seed)
    q <- z[k,,drop=FALSE]
    team <- paste0("#",q$seed," ",q$team)
    p <- plotly::plot_ly(x=q[[milestone]],y=team,type="bar",orientation="h",
      marker=list(color=orange),text=pct(q[[milestone]]),textposition="auto",
      hovertemplate="%{y}<br>Exact probability: %{x:.2%}<extra></extra>")
    plot_base(p,list(title="Exact advancement probability",tickformat=".0%",range=c(0,1.03)),
      list(title="",type="category",categoryorder="array",categoryarray=unname(team)),
      margin=list(l=150,r=24,b=45,t=10),legend=FALSE)
  }
  metric_choices <- c("Log loss"="log_loss","Brier score"="brier_score","Accuracy"="accuracy",
    "ROC AUC"="auc","Expected calibration error"="expected_calibration_error","Probability bias"="probability_bias")
  historical_plot <- function(z,metric_name) {
    metric_name <- one_of(metric_name,unname(metric_choices),"log_loss")
    y <- z[[metric_name]]
    is_pct <- metric_name%in%c("accuracy","expected_calibration_error","probability_bias")
    labels <- if(is_pct) pct(y,2) else fmt(y,4)
    colors <- ifelse(grepl("research",z$label,fixed=TRUE),blue,orange)
    p <- plotly::plot_ly(x=z$label,y=y,type="bar",marker=list(color=colors),text=labels,
      textposition="auto",hovertemplate=paste0("%{x}<br>",names(metric_choices)[match(metric_name,metric_choices)],
        if(is_pct) ": %{y:.2%}" else ": %{y:.4f}","<extra></extra>"))
    axis <- list(title=names(metric_choices)[match(metric_name,metric_choices)],rangemode="tozero")
    if(is_pct) axis$tickformat <- ".1%"
    if(metric_name%in%c("accuracy","auc")) axis$range <- c(0,1.05)
    plot_base(p,list(title="",type="category"),axis,margin=list(l=64,r=18,b=82,t=12),legend=FALSE)
  }
  bin_plot <- function(z,kind) {
    p <- plotly::plot_ly()
    p <- plotly::add_trace(p,x=c(0,1),y=c(0,1),type="scatter",mode="lines",name="Perfect calibration",
      line=list(color="#9AA8B7",dash="dash"),hoverinfo="skip",inherit=FALSE)
    labs <- unique(z$label)
    for(lab in labs) {
      q <- z[z$label==lab,,drop=FALSE]
      q <- q[order(q$mean_probability_or_confidence),,drop=FALSE]
      p <- plotly::add_trace(p,x=q$mean_probability_or_confidence,y=q$observed_rate,
        text=paste0("Games: ",q$games),type="scatter",mode="markers+lines",name=lab,
        marker=list(size=8,color=if(grepl("research",lab,fixed=TRUE)) blue else orange),
        line=list(color=if(grepl("research",lab,fixed=TRUE)) blue else orange,width=2),
        hovertemplate="%{x:.1%} predicted<br>%{y:.1%} observed<br>%{text}<extra>%{fullData.name}</extra>",
        inherit=FALSE)
    }
    plot_base(p,list(title=if(kind=="confidence") "Mean predicted confidence" else "Mean predicted probability",
      tickformat=".0%",range=c(0,1)),
      list(title=if(kind=="confidence") "Observed prediction accuracy" else "Observed Team A win rate",
        tickformat=".0%",range=c(0,1)),margin=list(l=66,r=15,b=90,t=10))
  }

  # The bracket card labels and feeder descriptions are the archived node
  # graph. The columns are not a new simulation or inference.
  feeder_text <- function(d,src,path) {
    if(src<0L) {
      s <- exact_row(d$cfp_seeds,"seed",-src)
      return(paste0("Seed ",s$seed,if(s$first_round_bye) " (bye)" else ""))
    }
    paste0("Winner: ",path$event_name[src])
  }
  bracket_ui <- function(d,method) {
    z <- selected_path(d,method)
    n <- d$cfp_nodes
    card <- function(i) {
      r <- z[i,,drop=FALSE]; node <- n[i,,drop=FALSE]
      teamline <- function(seed,name,p,selected,feed) div(class=paste("bracket-team",if(selected) "winner" else ""),
        div(class="bracket-feeder",feed),div(class="bracket-teamline",
          span(class="seed",paste0("#",seed)),span(class="bracket-name",name),strong(pct(p))),
        if(selected) span(class="bracket-pick-label","Projected winner"))
      div(class=paste("bracket-game",if(r$round==4) "final" else ""),
        div(class="bracket-game-name",r$event_name),
        teamline(r$seed_a,r$team_a,r$team_a_probability,r$picked_seed==r$seed_a,feeder_text(d,node$source_a,z)),
        teamline(r$seed_b,r$team_b,r$team_b_probability,r$picked_seed==r$seed_b,feeder_text(d,node$source_b,z)),
        div(class="bracket-foot",if(r$round==1) "Confirmed at release" else
          paste0("Event win: ",pct(r$unconditional_event_win_probability))))
    }
    # Lay each column out in feeder-tree order so each branch is visually
    # aligned with its downstream path, rather than chronological game order.
    walk <- function(i) {
      if(i<0L) return(integer())
      c(walk(n$source_a[i]),walk(n$source_b[i]),i)
    }
    tree_order <- walk(which(n$round==4L))
    if(length(tree_order)!=11L||!setequal(tree_order,seq_len(11L))) fail("invalid CFP feeder tree")
    div(class="bracket-viewport",role="region",`aria-label`="Archived CFP projected bracket",tabindex="0",
      div(class="bracket-board",lapply(seq_len(4),function(round)
        div(class=paste0("bracket-round round-",round),h$h3(round_labels[round]),
          div(class="bracket-games",lapply(tree_order[z$round[tree_order]==round],card))))))
  }

  build_ui <- function(d,v=prepare_views(d)) {
    f <- d$initial_forecasts
    summary <- d$snapshot_summary
    mchoices <- stats::setNames(f$event_id,paste0(f$event_name," — ",f$team_a_name," vs ",f$team_b_name))
    evchoices <- stats::setNames(d$cfp_nodes$event_id,paste0(round_labels[d$cfp_nodes$round]," · ",d$cfp_nodes$event_name))
    theme <- bslib::bs_theme(version=5,bg="#F3F6FA",fg=navy,primary=orange,secondary=blue)
    # Each tab has a stable ID and screen-reader-readable headings.
    pages <- list(
      shiny::tabPanel(tab_names[1],value=tab_keys[1],
        div(class="overview-hero",
          div(class="hero-content",status_badge("Frozen pregame release","verified"),
            h$h1("2026–27 bowl predictions"),
            h$p("Forecasts, playoff scenarios and a fixed confidence-points entry. Results and prospective performance are pending verification."),
            div(class="hero-action-row",shiny::actionButton("go_bowls","Explore bowl predictions",class="btn-primary hero-button"),
              shiny::actionButton("go_cfp","View the CFP bracket",class="btn-outline-light hero-button"))),
          div(class="hero-champion",span(class="hero-label","PROJECTED NATIONAL CHAMPION"),
            h$h2(d$contest_summary$projected_champion),
            div(class="hero-prob",pct(d$contest_summary$champion_probability,2)),
            h$p("Unconditional title probability · archived hybrid bracket"))),
        shiny::uiOutput("overview_metrics"),
        cols(
          panel("Highest-confidence original picks",shiny::uiOutput("top_picks"),
            description="Production ridge probabilities from the 37 original forecasts."),
          panel("Forecast coverage",shiny::uiOutput("coverage_summary"),
            h$div(class="section-rule"),h$h3("Public releases",class="subhead"),
            shiny::uiOutput("overview_releases"))),
        panel("First six scheduled matchups",DT::DTOutput("overview_slate"),
          description="Earliest archived kickoff times, not a live status feed.")),
      shiny::tabPanel(tab_names[2],value=tab_keys[2],
        panel_header("Bowl predictions","Compare the original, timestamped production ridge forecasts against the published tuned Elo benchmark."),
        div(class="filter-panel",
          shiny::selectInput("bowl_scope","Forecast cohort",choices=c("All original forecasts"="all","Contest games"="contest",
            "Non-contest games"="noncontest","CFP first round"="cfp","Non-CFP bowls"="noncfp"),selected="all"),
          shiny::selectInput("bowl_agreement","Model agreement",choices=c("All"="all","Agree"="Agree","Disagree"="Disagree","Elo tie"="Tie"),selected="all"),
          shiny::sliderInput("bowl_confidence","Minimum ridge pick probability (%)",min=50,max=100,value=50,step=1,post="%")),
        panel("Original matchup forecasts",shiny::uiOutput("bowl_count"),DT::DTOutput("bowl_table"),
          description="Ridge pick confidence is conditional on the confirmed matchup. Elo for ridge pick uses the same selected team."),
        panel("Later-round CFP projections",callout("Conditional scenarios only",
          "These seven archived path selections are not newly confirmed-matchup forecasts. Event-win probability is unconditional over all possible advancement paths in the frozen exact tournament model."),
          DT::DTOutput("bowl_conditional"),
          description="The original 37 forecasts and seven later-round projections remain separate.")),
      shiny::tabPanel(tab_names[3],value=tab_keys[3],
        panel_header("Team matchup explorer","Inspect the original 20 baseline matchup inputs and the two frozen win-probability estimates."),
        div(class="filter-panel single-filter",shiny::selectInput("matchup_id","Matchup",choices=mchoices,selected=f$event_id[1L])),
        shiny::uiOutput("matchup_title"),
        cols(panel("Win probability comparison",plotly::plotlyOutput("matchup_probability",height="310px"),
          description="Both models use the same archived Team A / Team B orientation."),
          panel("Matchup context",shiny::uiOutput("matchup_context"))),
        panel("Frozen baseline feature differences",
          shiny::selectInput("feature_group","Feature group",choices=c("All features",unique(feature_dictionary$group)),selected="All features"),
          DT::DTOutput("feature_table"),
          description="Team A minus Team B values, except the encoded venue and interaction terms. Values are shown in stored units; positive values do not necessarily favor Team A. Missing values are shown as unavailable; these are inputs, not feature importance or causal effects.")),
      shiny::tabPanel(tab_names[4],value=tab_keys[4],
        panel_header("College Football Playoff","Explore the two accepted, precomputed 12-team playoff paths and their full advancement distributions."),
        div(class="filter-panel single-filter",shiny::selectInput("cfp_method","Archived method",
          choices=c("Production ridge R1 + frozen Elo later"="HYBRID","Frozen Elo throughout"="ELO_ONLY"),selected="HYBRID")),
        shiny::uiOutput("cfp_metrics"),
        panel("Projected bracket",shiny::uiOutput("cfp_bracket"),
          description="Cards show the winner on the selected coherent path. Team percentages are conditional on the displayed matchup; later-round event-win percentages are unconditional. Feeder labels identify the archived advancement links."),
        cols(panel("Team advancement probabilities",
            shiny::selectInput("cfp_milestone","Milestone",choices=milestone_choices,selected="champion"),
            plotly::plotlyOutput("cfp_advancement_plot",height="465px"),
            description="Exact tournament distribution, not the selected bracket path."),
          panel("Advancement distribution",DT::DTOutput("cfp_advancement_table"),
            description="Exact probabilities for every seed. Monte Carlo title probabilities are from the archived 100,000 simulations per method.")),
        panel("Potential matchups",shiny::selectInput("cfp_event","Bracket event",choices=evchoices,selected=d$cfp_nodes$event_id[11L]),
          DT::DTOutput("cfp_pairs"),
          description="Matchup probability is the chance the two teams meet at this node. The two conditional win probabilities are given that matchup.")),
      shiny::tabPanel(tab_names[5],value=tab_keys[5],
        panel_header("Fixed contest entry","The 31 predictions and 496 confidence points recorded in the immutable entrant-confirmed submission registry."),
        shiny::uiOutput("contest_metrics"),
        callout("Entrant-confirmed selections","The bracket was independently verified as publicly accessible before the stated contest deadline. The actual external contest submission timestamp was not independently verified. The 56-point tiebreaker is a heuristic, not a score forecast.","note"),
        div(class="filter-panel",
          shiny::selectInput("contest_scope","Pick type",choices=c("All fixed picks"="all","Confirmed matchup"="confirmed","Conditional CFP event"="conditional"),selected="all"),
          shiny::selectInput("contest_sort","Sort by",choices=c("Confidence points (31 to 1)"="confidence","Original contest order"="order"),selected="confidence")),
        panel("Locked confidence picks",DT::DTOutput("contest_table"),
          description="Confidence ranking uses the archived probability basis. Conditional CFP picks are ranked by unconditional event-win probability, not just win probability against one projected opponent. No earned points have been computed."),
        panel("Schedule discrepancies",DT::DTOutput("contest_schedule"),
          description="Both contest-reported and archived schedules are preserved for the two conflicts; neither value is an actual verified kickoff.")),
      shiny::tabPanel(tab_names[6],value=tab_keys[6],
        panel_header("Prospective prediction performance","The evaluation plan is frozen, but Stage 7 result acquisition and scoring are paused."),
        shiny::uiOutput("performance_summary"),
        cols(panel("Original forecast evaluation",shiny::uiOutput("performance_empty")),
          panel("Evaluation eligibility",h$ul(class="clean-list",
            h$li("Verify participant identity, final result and actual kickoff."),
            h$li("Verify the probability release preceded the actual kickoff."),
            h$li("Preserve the original prediction and evaluate only the corresponding eligible outcome."),
            h$li("Keep conditional event, advancement and contest outcomes in separate cohorts.")))),
        panel("Registered evaluation cohorts",DT::DTOutput("cohort_table"),
          description="Registered and potential units have different meanings by cohort. Zero scored units is coverage, not zero accuracy or zero contest points.")),
      shiny::tabPanel(tab_names[7],value=tab_keys[7],
        panel_header("Model development","Retrospective research compares expanded ridge with an advanced efficiency-feature candidate. These results are not prospective bowl performance."),
        shiny::uiOutput("model_decision"),
        div(class="filter-panel",
          shiny::selectInput("model_scope","Historical comparison scope",choices=scope_choices,selected="pooled"),
          shiny::selectInput("model_metric","Comparison metric",choices=metric_choices,selected="log_loss")),
        cols(panel("Historical model comparison",plotly::plotlyOutput("model_metric_plot",height="340px"),
          shiny::uiOutput("metric_help")),
          panel("Retrospective metrics",DT::DTOutput("historical_table"),
            description="Both candidate fits use the same retrospective comparison games in the selected scope.")),
        cols(panel("Reliability by probability bin",plotly::plotlyOutput("reliability_plot",height="350px"),
          description="Observed Team A win rates versus mean predicted Team A probability; dashed line is perfect calibration."),
          panel("Confidence calibration",plotly::plotlyOutput("confidence_plot",height="350px"),
            description="Mean predicted pick confidence versus observed accuracy. Nonempty bins only; hover for sample size.")),
        panel("Frozen model roles",DT::DTOutput("model_registry_table"),
          description="The advanced candidate remains research only. No model artifact is loaded into this application.")),
      shiny::tabPanel(tab_names[8],value=tab_keys[8],
        panel_header("Methodology & data integrity","Review data provenance, forecast timing, scope and the frozen evaluation rules."),
        cols(panel("Verified release history",shiny::uiOutput("release_history")),
          panel("Snapshot integrity",shiny::uiOutput("integrity_summary"))),
        panel("Coverage and exclusions",DT::DTOutput("scope_table"),
          description="44 target events (37 original and seven conditional) plus three outside-target context events."),
        panel("Evaluation protocol",DT::DTOutput("policy_table"),
          description="Accepted Stage 7D.0 rules — no results or model metrics are generated by this app."),
        panel("Model review policy",DT::DTOutput("model_policy_table"),
          description="Accepted retrospective model-review restrictions.")))
    tabs <- do.call(shiny::tabsetPanel,c(list(id="hub_page",type="pills",selected="overview"),pages))
    shiny::fluidPage(theme=theme,
      h$head(h$title("College Football Bowl Prediction HUB"),h$link(rel="stylesheet",href="dashboard.css")),
      div(class="hub-header",div(class="hub-brand",span(class="hub-brand-mark","CFB"),
        div(h$div(class="hub-name","College Football Bowl Prediction HUB"),
          h$div(class="hub-byline","2026–27 postseason · Camden Wade"))),
        div(class="header-status",status_badge("Initial snapshot","verified"),
          status_badge("Results pending","pending"))),
      div(class="hub-main",tabs),
      div(class="hub-footer",span("College Football Bowl Prediction HUB"),
        span(paste("Frozen initial snapshot ·",date_text(summary$prepared_at_utc)))))
  }

  make_server <- function(d,v=prepare_views(d)) {
    force(d); force(v)
    function(input,output,session) {
      f <- d$initial_forecasts
      s <- d$snapshot_summary
      cs <- d$contest_summary
      shiny::observeEvent(input$go_bowls,shiny::updateTabsetPanel(session,"hub_page",selected="bowls"),ignoreInit=TRUE)
      shiny::observeEvent(input$go_cfp,shiny::updateTabsetPanel(session,"hub_page",selected="cfp"),ignoreInit=TRUE)

      output$overview_metrics <- shiny::renderUI(metric_grid(
        metric("Original forecasts",integer_text(nrow(f)),"37 confirmed at original release","accent"),
        metric("Model agreement",paste0(sum(f$production_elo_winner_agreement),"/",nrow(f)),
          paste(pct(mean(f$production_elo_winner_agreement)),"ridge / Elo pick agreement")),
        metric("Contest entry",integer_text(nrow(d$contest_picks)),paste(integer_text(cs$confidence_points_total),"assigned points")),
        metric("Verified results",integer_text(nrow(d$result_observations)),"Scoring pending","pending-metric")))
      output$top_picks <- shiny::renderUI({
        z <- v$bowls[order(-v$bowls$ridge_pick_probability,v$bowls$event_id),,drop=FALSE]
        h$div(lapply(seq_len(min(6,nrow(z))),function(i)
          probability_bar(z$ridge_pick[i],z$ridge_pick_probability[i],z$event[i])))
      })
      output$coverage_summary <- shiny::renderUI(div(class="coverage-list",
        div(class="coverage-labels",strong("44 target events"),span("47 context events")),
        div(class="coverage-track",role="img",`aria-label`="37 original forecasts and seven later round projections",
          div(class="coverage-original",style=paste0("width:",100*s$original_forecasts/s$target_events,"%")),
          div(class="coverage-conditional",style=paste0("width:",100*s$future_conditional_events/s$target_events,"%"))),
        div(class="legend-row",span(class="legend-swatch orange"),span(paste(s$original_forecasts,"original forecasts"))),
        div(class="legend-row",span(class="legend-swatch blue"),span(paste(s$future_conditional_events,"conditional CFP projections"))),
        div(class="legend-row",span(class="legend-swatch gray"),span(paste(s$outside_target_events,"outside-target context events"))),
        h$p(class="tiny-muted","Outside-target events are not part of the 44-event prediction population.")))
      output$overview_releases <- shiny::renderUI(div(class="release-mini",lapply(seq_len(nrow(d$release_timing)),function(i) {
        r <- d$release_timing[i,,drop=FALSE]
        div(class="release-mini-row",
          strong(if(r$release=="INITIAL_FORECASTS") "Initial forecasts" else "Contest bracket"),
          span(date_text(r$published_at_utc)),h$a(href=r$release_url,target="_blank",rel="noopener noreferrer","Public release"))
      })))
      output$overview_slate <- DT::renderDT({
        q <- utils::head(v$first,6L)
        dt(data.frame("Event"=q$event_name,"Scheduled kickoff (ET)"=date_text(q$scheduled_kickoff_at_release_utc),
          "Team A"=q$team_a_name,"Team B"=q$team_b_name,"Production pick"=q$predicted_winner,
          "Pick probability"=q$confidence,check.names=FALSE),percent="Pick probability",page=6,search=FALSE)
      },server=FALSE)

      bowls <- shiny::reactive({
        scope <- one_of(input$bowl_scope,c("all","contest","noncontest","cfp","noncfp"))
        agreement <- one_of(input$bowl_agreement,c("all","Agree","Disagree","Tie"))
        cutoff <- if(is.null(input$bowl_confidence)) 50 else input$bowl_confidence
        filter_bowls(v,scope,agreement,cutoff)
      })
      output$bowl_count <- shiny::renderUI(div(class="filter-result",
        paste(nrow(bowls()),"of",nrow(f),"original forecasts")))
      output$bowl_table <- DT::renderDT({
        z <- bowls()
        dt(data.frame("Event"=z$event,"Scheduled kickoff (ET)"=z$kickoff,
          "Team A"=z$team_a,"Team B"=z$team_b,"Ridge pick"=z$ridge_pick,
          "Ridge pick probability"=z$ridge_pick_probability,"Elo pick"=z$elo_pick,
          "Elo for ridge pick"=z$elo_for_ridge_pick,"Agreement"=z$agreement,
          "Contest"=ifelse(z$in_contest,"Included","Outside contest"),check.names=FALSE),
          percent=c("Ridge pick probability","Elo for ridge pick"),page=10)
      },server=FALSE)
      output$bowl_conditional <- DT::renderDT({
        z <- d$cfp_recommended_bracket[d$cfp_recommended_bracket$round>1L,,drop=FALSE]
        dt(data.frame("Event"=z$event_name,"Projected teams"=paste(z$team_a,"vs",z$team_b),
          "Projected winner"=z$pick,"Given projected matchup"=z$pick_probability,
          "Unconditional event win"=z$unconditional_event_win_probability,check.names=FALSE),
          percent=c("Given projected matchup","Unconditional event win"),page=7,search=FALSE)
      },server=FALSE)

      matchup <- shiny::reactive(exact_row(f,"event_id",one_of(input$matchup_id,f$event_id)))
      features <- shiny::reactive(matchup_features(d,matchup()$event_id,
        one_of(input$feature_group,c("All features",unique(feature_dictionary$group)))))
      output$matchup_title <- shiny::renderUI({
        q <- matchup()
        div(class="matchup-banner",div(span(class="tiny-muted",paste(q$event_name,"· Team A")),h$h2(q$team_a_name)),
          span(class="matchup-vs","vs"),div(h$h2(q$team_b_name),span(class="tiny-muted","Team B")),
          status_badge("Frozen original matchup","verified"))
      })
      output$matchup_probability <- plotly::renderPlotly(probability_plot(matchup()))
      output$matchup_context <- shiny::renderUI({
        q <- matchup()
        venue <- if(q$venue_advantage_a>0) "Team A home-field advantage" else
          if(q$venue_advantage_a<0) "Team B home-field advantage" else "Neutral-site encoding"
        div(class="detail-list",
          div(strong("Original winner"),span(q$predicted_winner)),
          div(strong("Pick probability"),span(pct(q$confidence,2))),
          div(strong("Scheduled kickoff (ET)"),span(date_text(q$scheduled_kickoff_at_release_utc))),
          div(strong("Venue input"),span(venue)),
          div(strong("Published probability model"),span("Expanded ridge · 20 baseline predictors")),
          div(strong("Result verification"),status_badge("Pending","pending")))
      })
      output$feature_table <- DT::renderDT({
        z <- features()
        values <- ifelse(is.finite(z$display_value),formatC(z$display_value,digits=4,format="fg"),"Unavailable")
        dt(data.frame("Feature"=z$label,"Group"=z$group,"Frozen input value"=values,
          "Unit"=z$unit,check.names=FALSE),page=20)
      },server=FALSE)

      cfp_method <- shiny::reactive(one_of(input$cfp_method,methods))
      cfp_path <- shiny::reactive(selected_path(d,cfp_method()))
      cfp_adv <- shiny::reactive(selected_advancement(d,cfp_method()))
      cfp_event <- shiny::reactive(one_of(input$cfp_event,d$cfp_nodes$event_id,d$cfp_nodes$event_id[11L]))
      cfp_pairs <- shiny::reactive(selected_pairs(d,cfp_method(),cfp_event()))
      output$cfp_metrics <- shiny::renderUI({
        z <- cfp_path(); a <- cfp_adv()
        winner <- z$pick[z$round==4L]
        k <- match(winner,a$team)
        metric_grid(metric("Projected champion",winner,method_label(cfp_method()),"accent"),
          metric("Title probability",pct(a$champion[k],2),"Exact unconditional probability"),
          metric("Bracket games",integer_text(nrow(z)),"4 first round · 7 conditional"),
          metric("Archived simulations",integer_text(s$simulation_count_per_method),"Per method; not rerun"))
      })
      output$cfp_bracket <- shiny::renderUI(bracket_ui(d,cfp_method()))
      output$cfp_advancement_plot <- plotly::renderPlotly(
        advancement_plot(cfp_adv(),one_of(input$cfp_milestone,unname(milestone_choices),"champion")))
      output$cfp_advancement_table <- DT::renderDT({
        z <- cfp_adv()
        z <- z[order(-z$champion,z$seed),,drop=FALSE]
        dt(data.frame("Seed"=z$seed,"Team"=z$team,"Quarterfinal"=z$reach_quarterfinal,
          "Semifinal"=z$reach_semifinal,"Final"=z$reach_final,"Champion"=z$champion,
          "MC champion"=z$mc_champion,check.names=FALSE),
          percent=c("Quarterfinal","Semifinal","Final","Champion","MC champion"),page=12,search=FALSE)
      },server=FALSE)
      output$cfp_pairs <- DT::renderDT({
        z <- cfp_pairs()
        dt(data.frame("Team A"=paste0("#",z$seed_a," ",z$team_a),
          "Team B"=paste0("#",z$seed_b," ",z$team_b),
          "Matchup probability"=z$matchup_probability,"A wins given matchup"=z$team_a_win_given_matchup,
          "B wins given matchup"=z$team_b_win_given_matchup,
          "Probability source"=human(z$probability_source),check.names=FALSE),
          percent=c("Matchup probability","A wins given matchup","B wins given matchup"),page=10)
      },server=FALSE)

      output$contest_metrics <- shiny::renderUI(metric_grid(
        metric("Fixed picks",integer_text(cs$contest_events),paste(cs$confirmed_matchups,"confirmed ·",cs$conditional_projections,"conditional"),"accent"),
        metric("Assigned points",integer_text(cs$confidence_points_total),"All point values 1–31"),
        metric("Points earned","Pending","No verified contest scores","pending-metric"),
        metric("Tiebreaker",integer_text(cs$championship_tiebreaker_total),"Combined championship points (heuristic)")))
      contest <- shiny::reactive(filter_contest(v,one_of(input$contest_scope,c("all","confirmed","conditional")),
        one_of(input$contest_sort,c("confidence","order"))))
      output$contest_table <- DT::renderDT({
        z <- contest()
        dt(data.frame("Points"=z$confidence_points,"Event"=z$event_name,
          "Pick"=z$selected_team,"Type"=ifelse(z$matchup_confirmed_at_preparation,"Confirmed matchup","Conditional projection"),
          "Contest ranking probability"=z$probability_used_for_confidence,
          "Given prepared matchup"=z$pick_win_probability_given_prepared_matchup,
          "Scheduled kickoff (contest ET)"=date_text(z$contest_reported_scheduled_kickoff_utc),
          "Earned points"=rep("Pending",nrow(z)),check.names=FALSE),
          percent=c("Contest ranking probability","Given prepared matchup"),page=10)
      },server=FALSE)
      output$contest_schedule <- DT::renderDT({
        z <- d$contest_picks[!d$contest_picks$scheduled_kickoff_agreement,,drop=FALSE]
        dt(data.frame("Event"=z$event_name,
          "Contest-reported (ET)"=date_text(z$contest_reported_scheduled_kickoff_utc),
          "Archived schedule (ET)"=date_text(z$archived_scheduled_kickoff_utc),
          "Disposition"=rep("Unresolved — actual kickoff unverified",nrow(z)),check.names=FALSE),page=5,search=FALSE)
      },server=FALSE)

      output$performance_summary <- shiny::renderUI(metric_grid(
        metric("Verified results",integer_text(nrow(d$result_observations)),"Final results in snapshot","pending-metric"),
        metric("Actual kickoffs verified",integer_text(s$actual_kickoffs_verified),"Timing eligibility pending"),
        metric("Original forecast games scored","0 / 37","Both models await verified results"),
        metric("Contest events scored","0 / 31","Pending is not an incorrect pick")))
      output$performance_empty <- shiny::renderUI(div(
        empty_state("Awaiting verified results",
          "Accuracy, log loss, Brier score, AUC and calibration will appear only after eligible outcomes are verified and scored."),
        div(class="pending-metrics",
          lapply(c("Accuracy","Log loss","Brier score","Calibration"),function(label)
            div(class="pending-item",span(label),strong("—")))),
        h$p(class="tiny-muted","No prospective metric is estimated from historical data or replaced with a zero.")))
      output$cohort_table <- DT::renderDT({
        z <- d$evaluation_cohorts
        dt(data.frame("Evaluation cohort"=human(z$cohort),"Unit"=human(z$unit),
          "Registered units"=z$registered_units,"Potential events"=z$potential_events,
          "Scored units"=z$scored_units,"Status"=human(z$status),check.names=FALSE),page=9,search=FALSE)
      },server=FALSE)

      model_scope <- shiny::reactive(one_of(input$model_scope,unname(scope_choices),"pooled"))
      historical <- shiny::reactive(historical_metrics(d,model_scope()))
      output$model_decision <- shiny::renderUI({
        z <- d$model_decision
        div(metric_grid(metric("Production model","Expanded ridge","Retained original production model","accent"),
          metric("Production training games",integer_text(z$production_training_games),paste(z$production_predictors,"baseline predictors")),
          metric("Research training games",integer_text(z$comparative_fit_training_games),paste(z$research_predictors,"candidate predictors")),
          metric("Comparative games",integer_text(z$comparative_games),paste(z$comparative_postseason_games,"postseason games"))),
          callout("Advanced candidate not promoted",
            "The original production model was retained. The 2024–25 comparison is descriptive retrospective research, not an untouched holdout, independently timestamped historical forecast series, or live postseason performance."))
      })
      output$model_metric_plot <- plotly::renderPlotly(historical_plot(historical(),
        one_of(input$model_metric,unname(metric_choices),"log_loss")))
      output$metric_help <- shiny::renderUI({
        m <- one_of(input$model_metric,unname(metric_choices),"log_loss")
        div(class="tiny-muted",switch(m,accuracy="Higher accuracy is better; it measures correct binary predictions.",
          auc="Higher ROC AUC indicates better discrimination.",probability_bias="Signed mean probability error; values nearer zero are preferable.",
          expected_calibration_error="Lower expected calibration error is preferable; it is bin-dependent.",
          "Lower is better. Smaller probability errors are rewarded."))
      })
      output$historical_table <- DT::renderDT({
        z <- historical()
        dt(data.frame("Historical model"=z$label,"Games"=z$games,"Log loss"=z$log_loss,
          "Brier"=z$brier_score,"Accuracy"=z$accuracy,"AUC"=z$auc,"Bias"=z$probability_bias,
          "Calibration error"=z$expected_calibration_error,check.names=FALSE),
          percent=c("Accuracy","Bias","Calibration error"),round=c("Log loss","Brier","AUC"),digits=4,page=2,search=FALSE)
      },server=FALSE)
      output$reliability_plot <- plotly::renderPlotly(bin_plot(historical_bins(d,model_scope(),"reliability"),"reliability"))
      output$confidence_plot <- plotly::renderPlotly(bin_plot(historical_bins(d,model_scope(),"confidence"),"confidence"))
      output$model_registry_table <- DT::renderDT({
        z <- d$model_registry
        dt(data.frame("Model family"=human(z$model_family),"Status"=human(z$status),
          "Predictors"=z$predictors,"Training games"=z$training_games,"Lambda"=z$lambda,
          "Calibration"=human(z$calibration_method),
          "Authorized forecasting role"=ifelse(z$eligible_for_separately_authorized_forecasting,"Production","Research only"),
          check.names=FALSE),round="Lambda",digits=6,page=2,search=FALSE)
      },server=FALSE)

      output$release_history <- shiny::renderUI(div(class="release-history",
        lapply(seq_len(nrow(d$release_timing)),function(i) {
          r <- d$release_timing[i,,drop=FALSE]
          div(class="release-record",status_badge("Public release verified","verified"),
            h$h3(if(r$release=="INITIAL_FORECASTS") "Original forecast release" else "Fixed contest bracket"),
            div(class="detail-list",
              div(strong("Published (ET)"),span(date_text(r$published_at_utc))),
              div(strong("Independently downloaded (ET)"),span(date_text(r$independently_verified_at_utc))),
              div(strong("Release"),h$a(href=r$release_url,target="_blank",rel="noopener noreferrer",r$release_tag))),
            h$p(class="tiny-muted","Actual kickoff and external contest submission timing are not independently verified in this snapshot."))
        })))
      output$integrity_summary <- shiny::renderUI(div(
        status_badge("Manifest-verified read-only data","verified"),
        div(class="detail-list",
          div(strong("Prepared (ET)"),span(date_text(s$prepared_at_utc))),
          div(strong("Snapshot tables"),span(as.character(length(d)))),
          div(strong("Snapshot type"),span("Initial unscored")),
          div(strong("Contest deadline (ET)"),span(date_text(s$contest_deadline_utc))),
          div(strong("Live results"),span("Not ingested"))),
        h$h3(class="subhead","Snapshot manifest SHA-256"),
        h$code(class="hash-code",snapshot_sha),
        h$h3(class="subhead","Original forecast SHA-256"),
        h$code(class="hash-code",s$initial_public_forecast_sha256),
        h$p(class="tiny-muted","The loader validates the manifest and every payload before loading any RDS file. No APIs, raw files, model objects or private evaluation audits are required by this application.")))
      output$scope_table <- DT::renderDT({
        z <- d$event_index
        dt(data.frame("Event"=z$event_name,"Target"=ifelse(z$target_event,"Yes","No"),
          "Original forecast"=ifelse(z$initial_forecast_registered,"Registered","Not registered"),
          "Matchup confirmed at release"=ifelse(z$participants_confirmed_at_release,"Yes","No"),
          "Tracking status"=human(z$tracking_status),check.names=FALSE),page=12)
      },server=FALSE)
      output$policy_table <- DT::renderDT({
        z <- d$evaluation_policy
        dt(data.frame("Policy"=human(z$item),"Accepted rule"=z$rule,check.names=FALSE),page=12)
      },server=FALSE)
      output$model_policy_table <- DT::renderDT({
        z <- d$model_review_policy
        dt(data.frame("Policy"=human(z$policy),"Accepted rule"=z$rule,check.names=FALSE),page=10)
      },server=FALSE)
    }
  }
  create_app <- function(app_dir=".") {
    d <- load_snapshot(app_dir)
    v <- prepare_views(d)
    shiny::shinyApp(ui=build_ui(d,v),server=make_server(d,v))
  }
  list(version=version,snapshot_run=snapshot_run,snapshot_sha=snapshot_sha,loader_sha=loader_sha,
    required_packages=deps,tab_names=tab_names,tab_keys=tab_keys,feature_dictionary=feature_dictionary,
    load_snapshot=load_snapshot,prepare_views=prepare_views,filter_bowls=filter_bowls,
    matchup_features=matchup_features,selected_path=selected_path,selected_advancement=selected_advancement,
    selected_pairs=selected_pairs,filter_contest=filter_contest,historical_metrics=historical_metrics,
    historical_bins=historical_bins,bracket_ui=bracket_ui,build_ui=build_ui,make_server=make_server,
    create_app=create_app)
})
