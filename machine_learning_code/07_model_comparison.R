# AI-assisted (ChatGPT), 2026-12-07
# KD44103 | Group 7 | Step 07: final retrospective 2026 comparison.
# MLR (regression benchmark) versus XGBoost only. No station-mean benchmark.
# Load frozen models, never refit or tune on test data. Source in RStudio.
rapidrail_comparison <- local({
  for (pkg in c('xgboost','ggplot2')) {
    if (!requireNamespace(pkg, quietly=TRUE)) stop('Install ', pkg, ' before running this script.')
  }
  src <- Filter(function(x) is.character(x) && length(x)==1L && file.exists(x),
                lapply(sys.frames(), function(x) x$ofile))
  root <- if(length(src)) dirname(normalizePath(tail(src,1)[[1]],winslash='/')) else getwd()
  if (basename(root) == "machine_learning" && basename(dirname(root)) == "02_code") {
    root <- dirname(dirname(root))
  }
  locate <- function(folder, filename, extra=character()) {
    candidates <- unique(c(file.path(root,folder,filename),file.path(getwd(),folder,filename),
                           file.path(root,filename),file.path(getwd(),filename),extra))
    found <- candidates[file.exists(candidates)]
    if(length(found)) path <- found[1] else {
      if(!interactive()) stop('Missing file: ',filename)
      message('Select ',filename,' from ',folder)
      path <- file.choose()
    }
    if(basename(path)!=filename) stop('Wrong file selected. Expected ',filename)
    normalizePath(path,winslash='/',mustWork=TRUE)
  }
  md5 <- function(path) unname(tools::md5sum(path))
  prepared_file <- locate('03_outputs/machine_learning/03_04_model_preparation','rapidrail_prepared_model_data.rds')
  mlr_file <- locate('03_outputs/machine_learning/05_multiple_linear_regression','rapidrail_mlr_model.rds')
  meta_file <- locate('03_outputs/machine_learning/06_xgboost_regression','rapidrail_xgboost_metadata.rds')
  xgb_file <- locate('03_outputs/machine_learning/06_xgboost_regression','rapidrail_xgboost_model.ubj',
                     file.path(dirname(meta_file),'rapidrail_xgboost_model.ubj'))
  p <- readRDS(prepared_file); m <- readRDS(mlr_file); x <- readRDS(meta_file)
  checksum <- md5(prepared_file)
  stopifnot(identical(checksum,m$prepared_data_md5), identical(checksum,x$prepared_data_md5),
            identical(p$input_md5,m$original_data_md5), identical(p$input_md5,x$original_data_md5),
            identical(md5(xgb_file),x$model_md5),
            identical(p$predictors,m$predictors), identical(p$predictors,x$predictors),
            identical(p$matrix_columns,m$matrix_columns), identical(p$matrix_columns,x$matrix_columns),
            identical(p$xgb_columns,x$xgb_columns), identical(p$contrasts,x$contrasts),
            identical(m$prediction_rule,'pmax(raw, 0)'), identical(x$prediction_rule,m$prediction_rule),
            identical(m$test_evaluated,FALSE), identical(x$test_evaluated,FALSE),
            m$training_rows==158314L, x$training_rows==158314L,
            inherits(m$model,'lm'), stats::nobs(m$model)==158314L,
            identical(names(coef(m$model)),p$matrix_columns), all(is.finite(coef(m$model))))
  tr <- p$train_final; te <- p$test
  stopifnot(nrow(tr)==158314L,nrow(te)==40880L,length(unique(te$origin))==146L,
            min(te$date)==as.Date('2026-01-01'),max(te$date)==as.Date('2026-10-07'),
            max(tr$date)<min(te$date), !anyDuplicated(te[c('date','origin')]),
            setequal(as.character(tr$origin),as.character(te$origin)),
            !anyNA(te[c('date',p$target,p$predictors)]),all(is.finite(te[[p$target]])),
            all(te[[p$target]]>=0), all(table(te$date)==146L))
  output <- file.path(root,'03_outputs/machine_learning/07_model_comparison'); dir.create(output,recursive=TRUE,showWarnings=FALSE)
  save_table <- function(d,n) write.csv(d,file.path(output,n),row.names=FALSE,na='')
  # Reproduce exact training encoding. No target column enters XGBoost input.
  mat <- model.matrix(delete.response(terms(p$model_formula)),te,contrasts.arg=p$contrasts)
  stopifnot(identical(colnames(mat),p$matrix_columns),nrow(mat)==nrow(te),all(is.finite(mat)))
  t0 <- proc.time()[['elapsed']]
  mlr_raw <- as.numeric(predict(m$model,newdata=te))
  mlr_seconds <- proc.time()[['elapsed']]-t0
  stopifnot(isTRUE(all.equal(mlr_raw,as.numeric(mat %*% coef(m$model)),tolerance=1e-7)))
  xmat <- mat[,p$xgb_columns,drop=FALSE]; colnames(xmat) <- x$safe_names
  stopifnot(length(x$safe_names)==ncol(xmat),!anyDuplicated(x$safe_names))
  dm <- xgboost::xgb.DMatrix(xmat,missing=NA_real_,nthread=x$nthread)
  booster <- xgboost::xgb.load(xgb_file)
  t0 <- proc.time()[['elapsed']]
  xgb_raw <- as.numeric(predict(booster,dm))
  xgb_seconds <- proc.time()[['elapsed']]-t0
  y <- te[[p$target]]
  raw <- list('Multiple Linear Regression'=mlr_raw,'XGBoost Regression'=xgb_raw)
  stopifnot(all(vapply(raw,function(v) length(v)==length(y)&&all(is.finite(v)),logical(1))))
  score <- function(actual,pred) {
    e <- actual-pred; sst <- sum((actual-mean(actual))^2)
    data.frame(observations=length(e),MAE=mean(abs(e)),RMSE=sqrt(mean(e^2)),
               R_squared=if(sst>0) 1-sum(e^2)/sst else NA_real_,mean_residual=mean(e),
               median_absolute_error=median(abs(e)),P90_absolute_error=unname(quantile(abs(e),.9)),
               overprediction_percent=100*mean(e<0))
  }
  pred <- lapply(raw,pmax,0)
  metrics <- do.call(rbind,lapply(names(pred),function(n) cbind(model=n,score(y,pred[[n]]))))
  rownames(metrics)<-NULL
  save_table(metrics,'01_test_metrics.csv')
  ranges <- do.call(rbind,lapply(names(raw),function(n) data.frame(model=n,negative_raw_predictions=sum(raw[[n]]<0),min_raw=min(raw[[n]]),max_raw=max(raw[[n]]),raw_MAE=mean(abs(y-raw[[n]])),raw_RMSE=sqrt(mean((y-raw[[n]])^2)))))
  save_table(ranges,'02_prediction_range_checks.csv')
  wide <- data.frame(date=te$date,origin=as.character(te$origin),day_of_week=as.character(te$day_of_week),
                     holiday_any_region=te$holiday_any_region,is_replacement=te$is_replacement,actual=y,
                     mlr_raw=mlr_raw,xgb_raw=xgb_raw,
                     mlr_predicted=pmax(mlr_raw,0),xgb_predicted=pmax(xgb_raw,0))
  save_table(wide,'03_test_predictions.csv')
  long <- do.call(rbind,lapply(names(pred),function(n) data.frame(date=te$date,origin=as.character(te$origin),
      actual=y,predicted=pred[[n]],residual=y-pred[[n]],model=n,
      day_type=ifelse(as.character(te$day_of_week)%in%c('6','7'),'Weekend','Weekday'),
      holiday=ifelse(te$holiday_any_region==1,'Holiday','Non-holiday'),month=format(te$date,'%Y-%m'))))
  long$model <- factor(long$model,levels=names(raw))
  group_score <- function(column){
    groups <- split(long,list(long$model,long[[column]]),drop=TRUE)
    do.call(rbind,lapply(groups,function(d) cbind(model=as.character(d$model[1]),group=d[[column]][1],score(d$actual,d$predicted))))
  }
  save_table(group_score('day_type'),'04_metrics_by_day_type.csv')
  save_table(group_score('holiday'),'05_metrics_by_holiday.csv')
  save_table(group_score('month'),'06_metrics_by_month.csv')
  save_table(group_score('origin'),'07_metrics_by_station.csv')
  daily <- aggregate(cbind(actual,mlr_predicted,xgb_predicted)~date,wide,sum)
  save_table(daily,'08_daily_network_predictions.csv')
  daily_scores <- do.call(rbind,lapply(c('mlr_predicted','xgb_predicted'),function(n) cbind(model=n,score(daily$actual,daily[[n]]))))
  save_table(daily_scores,'09_daily_network_metrics.csv')
  save_table(data.frame(file=c('Prepared data','MLR model','XGBoost metadata','XGBoost model'),md5=vapply(c(prepared_file,mlr_file,meta_file,xgb_file),md5,character(1))),'10_input_checksums.csv')
  save_table(data.frame(model=c('Multiple Linear Regression','XGBoost Regression'),prediction_seconds=c(mlr_seconds,xgb_seconds)),'11_prediction_timing.csv')
  # Five report-ready figures. Common scales for visual model comparison.
  library(ggplot2)
  theme_report <- theme_minimal(base_size=12)+theme(plot.title=element_text(face='bold'),panel.grid.minor=element_blank(),legend.position='bottom')
  save_plot <- function(g,n,w=9,h=5) ggsave(file.path(output,n),g,width=w,height=h,dpi=300,bg='white')
  palette <- c('Multiple Linear Regression'='#2878B5','XGBoost Regression'='#0D9488')
  error_plot_data <- rbind(data.frame(model=metrics$model,metric='MAE',value=metrics$MAE),data.frame(model=metrics$model,metric='RMSE',value=metrics$RMSE))
  error_plot_data$model <- factor(error_plot_data$model,levels=names(raw))
  save_plot(ggplot(error_plot_data,aes(model,value,fill=model))+geom_col(width=.65)+geom_text(aes(label=sprintf('%.0f',value)),vjust=-.4,size=3.5)+facet_wrap(~metric)+scale_fill_manual(values=palette)+scale_y_continuous(expand=expansion(mult=c(0,.15)))+labs(title='Test prediction errors by model',subtitle='2026 | 40,880 identical station-days | Lower is better',x=NULL,y='Trips per station-day')+theme_report+theme(axis.text.x=element_blank(),axis.ticks.x=element_blank()),'12_test_error_comparison.png')
  core <- long
  save_plot(ggplot(core,aes(actual,predicted))+geom_point(alpha=.08,size=.5,colour='#2878B5')+geom_abline(slope=1,intercept=0,linetype=2,colour='#C76B40')+facet_wrap(~model)+coord_equal()+labs(title='Actual versus predicted daily ridership',subtitle='2026 test | Nonnegative predictions',x='Actual trips per station-day',y='Predicted trips per station-day')+theme_report,'13_actual_vs_predicted.png',10,5.5)
  save_plot(ggplot(core,aes(predicted,residual))+geom_point(alpha=.08,size=.5,colour='#2878B5')+geom_hline(yintercept=0,linetype=2,colour='#C76B40')+facet_wrap(~model)+labs(title='Residuals by predicted demand',subtitle='Residual = actual minus prediction',x='Predicted trips per station-day',y='Residual (trips)')+theme_report,'14_residual_comparison.png',10,5)
  network <- rbind(data.frame(date=daily$date,trips=daily$actual,series='Actual'),data.frame(date=daily$date,trips=daily$mlr_predicted,series='MLR'),data.frame(date=daily$date,trips=daily$xgb_predicted,series='XGBoost'))
  save_plot(ggplot(network,aes(date,trips,colour=series,linetype=series))+geom_line(linewidth=.45)+scale_colour_manual(values=c(Actual='#222222',MLR='#2878B5',XGBoost='#0D9488'))+scale_y_continuous(labels=function(x) format(x,big.mark=',',scientific=FALSE))+labs(title='Daily ridership across 146 known stations',subtitle='Actual and predicted totals | 1 January–7 October 2026',x=NULL,y='Daily trips',colour=NULL,linetype=NULL)+theme_report,'15_daily_network_comparison.png',11,5)
  monthly <- group_score('month')
  save_plot(ggplot(monthly,aes(group,RMSE,colour=model,group=model))+geom_line(linewidth=.8)+geom_point(size=2)+scale_colour_manual(values=palette)+labs(title='Monthly test RMSE',subtitle='October covers 1–7 October only',x='Month',y='RMSE (trips per station-day)',colour=NULL)+theme_report+theme(axis.text.x=element_text(angle=45,hjust=1)),'16_monthly_rmse.png')
  ml <- metrics[metrics$model=='Multiple Linear Regression',]; xb <- metrics[metrics$model=='XGBoost Regression',]
  delta <- data.frame(MAE_reduction_percent=100*(ml$MAE-xb$MAE)/ml$MAE,RMSE_reduction_percent=100*(ml$RMSE-xb$RMSE)/ml$RMSE,R_squared_change=xb$R_squared-ml$R_squared)
  save_table(delta,'17_xgboost_vs_mlr_improvement.csv')
  # Use stored validation metrics; exclude raw diagnostic rows and other benchmarks.
  validation_columns <- c('model','partition','observations','MAE','RMSE','R_squared','mean_residual')
  validation_row <- function(artifact, model_name) {
    v <- artifact$validation_metrics
    v <- v[v$model == model_name & v$prediction_rule == 'pmax(raw, 0)', validation_columns, drop=FALSE]
    stopifnot(nrow(v)==1L, v$observations==53290L)
    v
  }
  validation_comparison <- rbind(validation_row(m,'Multiple Linear Regression'),
                                 validation_row(x,'XGBoost Regression'))
  save_table(validation_comparison,'18_validation_comparison.csv')
  writeLines(c('STEP 7 COMPLETED: 2026 FINAL RETROSPECTIVE MODEL COMPARISON',
    'No models refitted or tuned. All models evaluated on identical 40,880 station-days.',
    'MLR is the regression benchmark; XGBoost is the comparison model. Both use pmax(raw,0); raw diagnostic scores retained.',
    'Primary selection metric: RMSE; MAE and R-squared supplement it.',
    paste('Lowest test RMSE:',metrics$model[which.min(metrics$RMSE)]),
    '2026 was examined in an earlier experiment, so do not describe it as an untouched prospective test.',
    'Known stations only; new stations excluded. Lag and disruption features excluded.',
    'Advance holiday availability not audited. Calendar-based retrospective prediction.',
    'Tree-based year effects do not naturally extrapolate. Coefficients and importance are not causal.',
    'Daily totals describe only 146 known stations; network-level metrics have different units from station-day metrics.',
    'Prediction timing is a single run excluding matrix construction and model loading; not a system benchmark.'),file.path(output,'step07_summary.txt'))
  capture.output(sessionInfo(),file=file.path(output,'session_info.txt'))
  print(metrics,row.names=FALSE); print(delta,row.names=FALSE)
  cat('\nSTEP 7 COMPLETED SUCCESSFULLY\nOutputs: ',output,'\n',sep='')
  invisible(list(output_dir=output,metrics=metrics,improvement=delta))
})
