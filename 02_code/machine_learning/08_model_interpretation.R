# AI-assisted (ChatGPT), 2026-12-07
# KD44103 Group 7 | Step 08: post-test interpretation and residual diagnostics
# Reads existing CSV exports only; does not train, tune, or alter either model.
rapidrail_step08 <- local({
  if (!requireNamespace('ggplot2', quietly=TRUE)) stop('Install ggplot2 with install.packages("ggplot2") first.')
  library(ggplot2)
  src <- Filter(function(x) is.character(x) && length(x)==1L && file.exists(x),
                lapply(sys.frames(), function(x) x$ofile))
  root <- if(length(src)) dirname(normalizePath(tail(src,1)[[1]], winslash='/')) else getwd()
  if (basename(root) == "machine_learning" && basename(dirname(root)) == "02_code") {
    root <- dirname(dirname(root))
  }
  locate <- function(folder, filename) {
    candidates <- unique(c(file.path(root,folder,filename), file.path(getwd(),folder,filename),
                           file.path(root,filename), file.path(getwd(),filename)))
    found <- candidates[file.exists(candidates)]
    if(length(found)) path <- found[1] else {
      if(!interactive()) stop('Missing ', filename)
      message('Select ', filename, ' from ', folder)
      path <- file.choose()
    }
    if(basename(path)!=filename) stop('Expected ', filename)
    normalizePath(path, winslash='/', mustWork=TRUE)
  }
  step7 <- '03_outputs/machine_learning/07_model_comparison'
  prediction_file <- locate(step7,'03_test_predictions.csv')
  metric_file <- file.path(dirname(prediction_file),'01_test_metrics.csv')
  if(!file.exists(metric_file)) metric_file <- locate(step7,'01_test_metrics.csv')
  coef_file <- locate('03_outputs/machine_learning/05_multiple_linear_regression','09_final_mlr_coefficients.csv')
  importance_file <- locate('03_outputs/machine_learning/06_xgboost_regression','12_grouped_feature_importance.csv')
  read <- function(path) read.csv(path, stringsAsFactors=FALSE, check.names=FALSE)
  p <- read(prediction_file); reported <- read(metric_file); co <- read(coef_file); imp <- read(importance_file)
  required <- c('date','origin','day_of_week','holiday_any_region','is_replacement','actual',
                'mlr_raw','xgb_raw','mlr_predicted','xgb_predicted')
  stopifnot(all(required %in% names(p)), !anyNA(p[required]), nrow(p)==40880L,
            !anyDuplicated(p[c('date','origin')]), length(unique(p$origin))==146L)
  p$date <- as.Date(p$date)
  numeric_cols <- c('actual','mlr_raw','xgb_raw','mlr_predicted','xgb_predicted')
  stopifnot(!anyNA(p$date), min(p$date)==as.Date('2026-01-01'), max(p$date)==as.Date('2026-10-07'),
            length(unique(p$date))==280L, all(table(p$date)==146L), all(table(p$origin)==280L),
            all(vapply(p[numeric_cols],function(z) is.numeric(z)&&all(is.finite(z)),logical(1))),
            all(p$actual>=0), all(p$actual==floor(p$actual)),
            all(as.character(p$day_of_week)%in%as.character(1:7)), all(p$holiday_any_region%in%c(0,1)),
            isTRUE(all.equal(p$mlr_predicted,pmax(p$mlr_raw,0), tolerance=1e-8)),
            isTRUE(all.equal(p$xgb_predicted,pmax(p$xgb_raw,0), tolerance=1e-8)))
  p <- p[order(p$origin,p$date),]
  output <- file.path(root,'03_outputs/machine_learning/08_model_interpretation')
  dir.create(output,recursive=TRUE,showWarnings=FALSE)
  save_table <- function(d,n) write.csv(d,file.path(output,n),row.names=FALSE,na='')
  save_plot <- function(g,n,w=9,h=5) ggsave(file.path(output,n),g,width=w,height=h,dpi=300,bg='white')
  model_names <- c('Multiple Linear Regression','XGBoost Regression')
  palette <- setNames(c('#2878B5','#0D9488'),model_names)
  theme_report <- theme_minimal(base_size=12)+theme(plot.title=element_text(face='bold'),panel.grid.minor=element_blank(),legend.position='bottom')
  fmt <- function(z) format(z,big.mark=',',scientific=FALSE,trim=TRUE)
  score <- function(a,f) {
    e <- a-f; sst <- sum((a-mean(a))^2)
    data.frame(n=length(e),MAE=mean(abs(e)),RMSE=sqrt(mean(e^2)),
               R_squared=if(sst>0) 1-sum(e^2)/sst else NA_real_,
               mean_residual=mean(e),median_residual=median(e),
               median_absolute_error=median(abs(e)),P90_absolute_error=unname(quantile(abs(e),.9)),
               P95_absolute_error=unname(quantile(abs(e),.95)),
               overprediction_percent=100*mean(e<0),underprediction_percent=100*mean(e>0),
               exact_prediction_percent=100*mean(e==0))
  }
  long <- rbind(data.frame(p[c('date','origin','actual','day_of_week','holiday_any_region','is_replacement')],model=model_names[1],predicted=p$mlr_predicted,raw=p$mlr_raw),
                data.frame(p[c('date','origin','actual','day_of_week','holiday_any_region','is_replacement')],model=model_names[2],predicted=p$xgb_predicted,raw=p$xgb_raw))
  long$model <- factor(long$model,levels=model_names)
  long$residual <- long$actual-long$predicted
  long$absolute_error <- abs(long$residual)
  overall <- do.call(rbind,lapply(split(long,long$model),function(d) {
    e <- d$residual; k <- ceiling(.01*nrow(d)); se <- sort(e^2,decreasing=TRUE)
    cbind(model=as.character(d$model[1]),score(d$actual,d$predicted),
          negative_raw_predictions=sum(d$raw<0),
          top_1pct_squared_error_share=if(sum(se)>0) sum(head(se,k))/sum(se) else NA_real_)
  }))
  # Reconcile exported Step 7 metrics before interpreting the new diagnostics.
  idx <- match(overall$model,reported$model)
  stopifnot(!anyNA(idx), nrow(reported)==2L, all(overall$n==reported$observations[idx]))
  for(nm in c('MAE','RMSE','R_squared','mean_residual','median_absolute_error','P90_absolute_error','overprediction_percent')) {
    if(!isTRUE(all.equal(unname(overall[[nm]]),unname(reported[[nm]][idx]),tolerance=1e-8))) stop('Step 7 mismatch: ',nm)
  }
  save_table(overall,'01_residual_summary.csv')
  # Paired comparison by station; RMSE reduction is absolute, in trips/station-day.
  stations <- do.call(rbind,lapply(split(p,p$origin),function(d) {
    m <- score(d$actual,d$mlr_predicted); x <- score(d$actual,d$xgb_predicted)
    data.frame(origin=d$origin[1],observations=nrow(d),mean_actual=mean(d$actual),
               mlr_MAE=m$MAE,xgb_MAE=x$MAE,mlr_RMSE=m$RMSE,xgb_RMSE=x$RMSE,
               mlr_R_squared=m$R_squared,xgb_R_squared=x$R_squared,
               mlr_bias=m$mean_residual,xgb_bias=x$mean_residual,
               RMSE_reduction=m$RMSE-x$RMSE,
               RMSE_reduction_percent=if(m$RMSE>0) 100*(m$RMSE-x$RMSE)/m$RMSE else NA_real_,
               winner=if(abs(m$RMSE-x$RMSE)<1e-8) 'Tie' else if(m$RMSE>x$RMSE) 'XGBoost' else 'MLR')
  }))
  stations <- stations[order(-stations$RMSE_reduction),]
  save_table(stations,'02_paired_station_performance.csv')
  winners <- as.data.frame(table(factor(stations$winner,levels=c('XGBoost','MLR','Tie'))))
  names(winners) <- c('winner','stations'); winners$percent <- 100*winners$stations/nrow(stations)
  save_table(winners,'03_station_win_counts.csv')
  em <- abs(p$actual-p$mlr_predicted); ex <- abs(p$actual-p$xgb_predicted)
  row_win <- data.frame(winner=c('XGBoost','MLR','Tie'), observations=c(sum(em-ex>1e-8),sum(ex-em>1e-8),sum(abs(em-ex)<=1e-8)))
  row_win$percent <- 100*row_win$observations/nrow(p)
  save_table(row_win,'04_paired_observation_wins.csv')
  # Demand bands defined from observed test outcomes for diagnostics only, never training.
  long$demand_band <- cut(long$actual,breaks=c(-Inf,1000,3000,6000,10000,Inf),right=FALSE,
                          labels=c('0–999','1,000–2,999','3,000–5,999','6,000–9,999','10,000+'))
  long$day_type <- ifelse(long$day_of_week %in% c(6,7),'Weekend','Weekday')
  long$holiday <- ifelse(long$holiday_any_region==1,'Holiday','Non-holiday')
  long$month <- format(long$date,'%Y-%m')
  by_group <- function(key) do.call(rbind,lapply(split(long,list(long$model,long[[key]]),drop=TRUE),function(d) {
    cbind(model=as.character(d$model[1]),group=as.character(d[[key]][1]),score(d$actual,d$predicted))
  }))
  bands <- by_group('demand_band'); save_table(bands,'05_errors_by_actual_demand_band.csv')
  save_table(by_group('day_type'),'06_errors_by_day_type.csv')
  save_table(by_group('holiday'),'07_errors_by_holiday.csv')
  save_table(by_group('month'),'08_errors_by_month.csv')
  # Within each station, compare consecutive-day and same-weekday residual dependence.
  # Complete 280-day panels have already been checked; also confirm no gaps.
  safe_cor <- function(a,b) if(length(a)>1L && sd(a)>0 && sd(b)>0) cor(a,b) else NA_real_
  lag_corr <- function(e,k) safe_cor(head(e,-k),tail(e,-k))
  dependence <- do.call(rbind,lapply(split(long,list(long$model,long$origin),drop=TRUE),function(d) {
    d <- d[order(d$date),]; stopifnot(all(as.numeric(diff(d$date))==1))
    data.frame(model=as.character(d$model[1]),origin=d$origin[1],lag1=lag_corr(d$residual,1),lag7=lag_corr(d$residual,7))
  }))
  save_table(dependence,'09_station_residual_autocorrelation.csv')
  dep_summary <- do.call(rbind,lapply(split(dependence,dependence$model),function(d) data.frame(model=d$model[1],
    median_lag1=median(d$lag1,na.rm=TRUE),median_lag7=median(d$lag7,na.rm=TRUE),
    valid_lag1=sum(is.finite(d$lag1)),valid_lag7=sum(is.finite(d$lag7)))))
  save_table(dep_summary,'10_residual_autocorrelation_summary.csv')
  # Most extreme under- and overpredictions, no causal explanation inferred.
  extreme <- do.call(rbind,lapply(split(long,long$model),function(d) {
    a <- head(d[order(-d$residual),],20); b <- head(d[order(d$residual),],20)
    rbind(cbind(direction='Largest underpredictions',a),cbind(direction='Largest overpredictions',b))
  }))
  save_table(extreme[c('model','direction','date','origin','actual','predicted','residual','holiday_any_region')], '11_extreme_errors.csv')
  daily <- aggregate(cbind(actual,mlr_predicted,xgb_predicted)~date,p,sum)
  daily$mlr_residual <- daily$actual-daily$mlr_predicted; daily$xgb_residual <- daily$actual-daily$xgb_predicted
  save_table(daily,'12_daily_146_station_residuals.csv')
  network <- rbind(cbind(model=model_names[1],score(daily$actual,daily$mlr_predicted)),cbind(model=model_names[2],score(daily$actual,daily$xgb_predicted)))
  save_table(network,'13_daily_146_station_metrics.csv')
  # Interpret final MLR slopes and XGBoost grouped Gain; do not compare coefficients and Gain directly.
  stopifnot(all(c('term','estimate')%in%names(co)),all(c('predictor','Gain','Cover','Frequency')%in%names(imp)))
  calendar <- co[grepl('^(year$|month|day_of_week|holiday_any_region$|is_replacement$)',co$term),c('term','estimate')]
  stopifnot(nrow(calendar)==20L,all(is.finite(calendar$estimate)))
  calendar$reference <- ifelse(grepl('^month',calendar$term),'January',ifelse(grepl('^day_of_week',calendar$term),'Monday',ifelse(calendar$term=='year','One additional year',ifelse(calendar$term=='holiday_any_region','No holiday in covered regions','Not a replacement holiday'))))
  calendar$interpretation_unit <- 'Estimated difference in trips per station-day, holding other model inputs constant'
  save_table(calendar,'14_mlr_calendar_coefficients.csv')
  stopifnot(setequal(imp$predictor,c('origin','year','month','day_of_week','holiday_any_region','is_replacement')),
            all(is.finite(imp$Gain)),abs(sum(imp$Gain)-1)<1e-6)
  imp$Gain_percent <- 100*imp$Gain; imp <- imp[order(-imp$Gain),]
  save_table(imp,'15_xgboost_grouped_importance.csv')
  # Report figures: complete observations for distributions, no deletion of valid extreme errors.
  save_plot(ggplot(stations,aes(mlr_RMSE,xgb_RMSE))+geom_point(aes(colour=winner),alpha=.8,size=2)+
    geom_abline(slope=1,intercept=0,linetype=2)+coord_equal()+scale_colour_manual(values=c(XGBoost='#0D9488',MLR='#2878B5',Tie='grey50'))+
    scale_x_continuous(labels=fmt)+scale_y_continuous(labels=fmt)+labs(title='Station-level model performance',subtitle='Points below diagonal: XGBoost has lower RMSE',x='MLR RMSE (trips per station-day)',y='XGBoost RMSE (trips per station-day)',colour='Lower RMSE')+theme_report,'16_station_rmse_comparison.png',8,6)
  top <- rbind(head(stations,10),tail(stations,8)); top <- top[!duplicated(top$origin),]
  save_plot(ggplot(top,aes(reorder(origin,RMSE_reduction),RMSE_reduction,fill=winner))+geom_col()+coord_flip()+geom_hline(yintercept=0)+
    scale_fill_manual(values=c(XGBoost='#0D9488',MLR='#2878B5',Tie='grey50'))+scale_y_continuous(labels=fmt)+
    labs(title='Largest station-level improvements and exceptions',subtitle='Positive = XGBoost lower RMSE; negative = MLR lower RMSE',x=NULL,y='MLR RMSE minus XGBoost RMSE',fill='Lower RMSE')+theme_report,'17_station_improvement.png',10,7)
  bands$group <- factor(bands$group,levels=levels(long$demand_band))
  save_plot(ggplot(bands,aes(group,RMSE,fill=model))+geom_col(position='dodge')+scale_fill_manual(values=palette)+scale_y_continuous(labels=fmt)+
    labs(title='Prediction errors by observed demand level',subtitle='Descriptive test-period bands; not model inputs',x='Actual daily station trips',y='RMSE (trips per station-day)',fill=NULL)+theme_report+theme(axis.text.x=element_text(angle=25,hjust=1)),'18_demand_band_rmse.png')
  save_plot(ggplot(long,aes(absolute_error,colour=model))+stat_ecdf(geom='step',linewidth=.8)+scale_colour_manual(values=palette)+
    scale_x_continuous(labels=fmt)+coord_cartesian(xlim=c(0,unname(quantile(long$absolute_error,.99))))+
    labs(title='Cumulative distribution of absolute prediction errors',subtitle='All observations included; display limited to pooled 99th percentile',x='Absolute error (trips per station-day)',y='Proportion at or below error',colour=NULL)+theme_report,'19_absolute_error_ecdf.png')
  save_plot(ggplot(dependence,aes(model,lag1,fill=model))+geom_boxplot(width=.5)+geom_hline(yintercept=0,linetype=2)+scale_fill_manual(values=palette)+
    labs(title='Consecutive-day residual correlation by station',subtitle='146 station-specific correlations per model; descriptive, not an independence test',x=NULL,y='Lag-1 residual correlation')+theme_report+theme(legend.position='none'),'20_residual_autocorrelation.png')
  day_long <- rbind(data.frame(date=daily$date,residual=daily$mlr_residual,model=model_names[1]),data.frame(date=daily$date,residual=daily$xgb_residual,model=model_names[2]))
  save_plot(ggplot(day_long,aes(date,residual,colour=model))+geom_line(linewidth=.55)+geom_hline(yintercept=0,linetype=2)+scale_colour_manual(values=palette)+scale_y_continuous(labels=fmt)+
    labs(title='Daily aggregate prediction bias',subtitle='Actual minus predicted | 146 existing stations only',x=NULL,y='Residual (trips per day)',colour=NULL)+theme_report,'21_daily_network_residuals.png',11,5)
  save_plot(ggplot(imp,aes(reorder(predictor,Gain_percent),Gain_percent))+geom_col(fill='#0D9488')+coord_flip()+
    labs(title='XGBoost grouped feature importance',subtitle='Relative Gain from tree splits; not causal effects or R-squared',x=NULL,y='Share of Gain (%)')+theme_report,'22_xgboost_feature_importance.png')
  save_table(data.frame(file=c('Test predictions','Step 7 metrics','MLR coefficients','XGBoost grouped importance'),
    md5=unname(tools::md5sum(c(prediction_file,metric_file,coef_file,importance_file)))),'23_input_checksums.csv')
  summary_lines <- c('STEP 8: POST-TEST MODEL INTERPRETATION AND RESIDUAL ANALYSIS',
    'Step 7 metrics independently recalculated from exported predictions and matched.',
    'No models trained or tuned; results are descriptive diagnostics only.',
    sprintf('XGBoost lower RMSE at %d of %d stations.',sum(stations$winner=='XGBoost'),nrow(stations)),
    sprintf('XGBoost smaller absolute error on %.2f%% of station-days.',row_win$percent[row_win$winner=='XGBoost']),
    sprintf('Median station lag-1 residual correlation: MLR %.3f; XGBoost %.3f.',dep_summary$median_lag1[match(model_names[1],dep_summary$model)],dep_summary$median_lag1[match(model_names[2],dep_summary$model)]),
    'Residual dependence suggests remaining temporal structure, not necessarily a causal relationship.',
    'MLR coefficients are conditional associations on the raw model scale, before nonnegative clipping. Nominal significance tests are not interpreted due to panel dependence.',
    'XGBoost Gain is relative tree split improvement; grouped station importance combines many dummy columns. Gain does not measure direction, causal impact, or explained variance.',
    'Nonlinear station-calendar interactions are a plausible explanation for improved accuracy, not a proven mechanism without a controlled ablation.',
    'Tree ensembles cannot naturally extrapolate a continuous year trend outside training support.',
    'Scope: 146 existing stations; 20 unseen stations excluded; historical lags and disruption predictors excluded. Advance holiday availability not audited.',
    'Test-period results were examined in earlier experiments; retrospective comparison, not untouched prospective forecast.',
    'Extreme errors are reported without attributing them to unverified events. No test-driven model changes.',
    'CSV exports are inspected here; coefficient and importance files are assumed to be the matching final Step 5/6 exports. Input MD5 hashes saved for provenance.')
  writeLines(summary_lines,file.path(output,'step08_summary.txt'))
  capture.output(sessionInfo(),file=file.path(output,'session_info.txt'))
  print(overall,row.names=FALSE); print(winners,row.names=FALSE); print(row_win,row.names=FALSE); print(dep_summary,row.names=FALSE)
  cat('\nSTEP 8 COMPLETED SUCCESSFULLY\nOutputs: ',output,'\n',sep='')
  invisible(list(output_dir=output,overall=overall,stations=stations,winners=winners,dependence=dep_summary))
})
