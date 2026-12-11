# Predictive Thermal Safety Assessment of Lithium-Ion Batteries for Mining Applications Using Explainable Machine Learning
# Laboratory ARC forecasting; mining applications are prospective, not field-validated.
CONFIG <- list(
  input_file='battery_data.xlsx', input_sheet='Sheet 1', prefer_imported=FALSE,
  output_dir=file.path(path.expand('~/Downloads'),'battery_arc_research_v43_corrected'),
  horizons=c(5,15,30), tolerance_min=0.26,
  # Verify the source workbook time axis is in minutes before interpreting horizons.
  time_unit='minutes',
  train_frac=0.60, validation_frac=0.20,
  cv_folds=4L, seed=20261013L, cores=2L,
  max_gap_min=2, lookback=8L, max_plot_points=1200L,
  tuning_budget=24L, min_cv_improvement=0.01,
  shrink_grid=c(0,0.25,0.5,0.75,1),
  min_selection_gain=0.02, event_quantile=0.90,
  event_min_recall=0.70, event_min_precision=0.10,
  classifier_min_train_events=15L, classifier_min_validation_events=5L,
  event_cv_min_positive=5L, event_cv_min_negative=20L,
  event_cv_min_qualified_folds=2L, event_cv_min_fold_fraction=0.50,
  classifier_threshold_grid=seq(0.05,0.95,by=0.025),
  episode_merge_gap_min=5, episode_min_observations=2L,
  episode_alarm_min_precision=0.10, episode_alarm_min_recall=0.70,
  episode_min_lead_min=0, episode_max_lead_multiplier=1,
  event_threshold_grid=seq(0.10,1.50,by=0.05),
  drift_warn_ratio=3.0, min_baseline_gain=0.01,
  max_trend_rate_temp=5, max_trend_rate_pressure=0.2,
  min_event_train_n=30L,
  lstm_units=c(12L,24L),
  lstm_epochs=12L, lstm_batch=64L, local_explanations=3L,
  explanation_background=150L, explain_horizon=15,
  quick=FALSE
)
options(stringsAsFactors=FALSE,scipen=6)
set.seed(CONFIG$seed)
dir.create(CONFIG$output_dir,recursive=TRUE,showWarnings=FALSE)
OUT <- CONFIG$output_dir
LOG <- file.path(OUT,'pipeline_log.txt')
writeLines('Battery ARC forecasting and thermal-risk analysis: reproducible run log',LOG)
if(!identical(CONFIG$time_unit,'minutes')) stop('The forecast horizon requires an input time axis in minutes.')
logmsg <- function(...) { s <- paste0(...,collapse=''); cat(s,'\n'); cat(s,'\n',file=LOG,append=TRUE) }
stopmsg <- function(...) { logmsg('FATAL: ',...); stop(paste0(...,collapse=''),call.=FALSE) }
ESSENTIAL_CSV <- c(
  'input_audit.csv',
  'chronological_split.csv',
  'validation_selected_models.csv',
  'validation_selected_heldout_performance.csv',
  'test_predictions.csv',
  'test_metrics_long.csv',
  'cv_hyperparameter_audit.csv',
  'predictive_uncertainty_interval_summary.csv',
  'heldout_regime_metrics.csv',
  'validation_selected_regime_metrics.csv',
  'event_classifier_qualification_status.csv',
  'chronological_feature_distribution_shift.csv',
  'forecast_horizon_thermal_safety_summary.csv',
  'manuscript_forecasting_and_safety_evidence.csv'
)
writecsv <- function(x,nm) {
  if(!nm %in% ESSENTIAL_CSV) return(invisible(NULL))
  if(!is.data.frame(x)) x <- as.data.frame(x)
  utils::write.csv(x,file.path(OUT,nm),row.names=FALSE,na='')
}

needed <- c('readxl','ggplot2','patchwork','ranger','xgboost')
missing <- needed[!vapply(needed,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stopmsg('Install packages: install.packages(c(',paste(shQuote(missing),collapse=','),'))')
suppressPackageStartupMessages({library(ggplot2);library(patchwork)})
HAS_LGB <- requireNamespace('lightgbm',quietly=TRUE)
HAS_KERAS <- requireNamespace('keras3',quietly=TRUE)
if(CONFIG$quick) { CONFIG$cv_folds <- 2L; CONFIG$tuning_budget <- 2L; CONFIG$lstm_epochs <- 3L }
logmsg('LightGBM installed: ',HAS_LGB,'; keras3 installed: ',HAS_KERAS)
resolve_file <- function(x) {
  candidates <- unique(c(path.expand(x),file.path(getwd(),basename(x)),
    file.path(path.expand('~/Downloads'),basename(x)),
    file.path(path.expand('~/Documents'),basename(x))))
  candidates <- candidates[file.exists(candidates)]
  if(!length(candidates)) return(NULL)
  if(length(candidates)>1L) logmsg('Multiple workbook copies; using ',candidates[1],
                                  '. Set CONFIG$input_file to an absolute path if needed.')
  normalizePath(candidates[1])
}
num <- function(x) suppressWarnings(as.numeric(gsub(',','',trimws(as.character(x)),fixed=TRUE)))
clean_dat <- function(x) {
  if(ncol(x)<10L) stopmsg('DAT must have at least 10 columns; found ',ncol(x))
  x <- as.data.frame(x[,1:10,drop=FALSE],check.names=FALSE)
  names(x) <- c('time','temp','temp_rate_instrument','pressure','top','side',
                'bottom','gas','shield','mode')
  x[] <- lapply(x,num)
  x <- x[is.finite(x$time)&is.finite(x$temp)&is.finite(x$pressure),,drop=FALSE]
  x <- x[order(x$time),,drop=FALSE]
  x <- x[!duplicated(x$time,fromLast=TRUE),,drop=FALSE]
  rownames(x) <- NULL
  if(nrow(x)<500L || any(diff(x$time)<=0)) stopmsg('DAT invalid: need >=500 distinct, increasing time observations.')
  x
}
read_dat <- function() {
  if(isTRUE(CONFIG$prefer_imported) && exists('battery_data',envir=.GlobalEnv)) {
    z <- get('battery_data',envir=.GlobalEnv)
    if(is.data.frame(z) && ncol(z)>=10 && nrow(z)>=500) {
      logmsg('Using imported RStudio battery_data: ',nrow(z),' x ',ncol(z))
      return(clean_dat(z))
    }
  }
  f <- resolve_file(CONFIG$input_file)
  if(is.null(f)) {
    if(exists('battery_data',envir=.GlobalEnv)) {
      z <- get('battery_data',envir=.GlobalEnv)
      if(is.data.frame(z) && ncol(z)>=10 && nrow(z)>=500) {
        logmsg('Workbook not found; using valid imported DAT object.')
        return(clean_dat(z))
      }
    }
    stopmsg('Cannot find battery_data.xlsx or valid 10-column imported battery_data.')
  }
  sheets <- readxl::excel_sheets(f)
  sh <- CONFIG$input_sheet
  if(!nzchar(sh)) {
    if('Sheet 1' %in% sheets) sh <- 'Sheet 1' else sh <- sheets[1]
  }
  if(!sh %in% sheets) stopmsg('Worksheet not found: ',sh,'. Available: ',paste(sheets,collapse=', '))
  logmsg('Reading DAT A:J from ',f,' / ',sh)
  raw <- as.data.frame(readxl::read_excel(f,sheet=sh,
     range=readxl::cell_limits(c(1L,1L),c(NA_integer_,10L)),
     col_names=FALSE,col_types='text',.name_repair='minimal'))
  clean_dat(raw)
}
dat <- read_dat()
logmsg('Valid DAT rows: ',nrow(dat),' | time ',min(dat$time),' to ',max(dat$time),' min')
writecsv(data.frame(field=names(dat),missing=vapply(dat,function(z)sum(!is.finite(z)),integer(1))),
         'input_audit.csv')
lagx <- function(x,k=1L) if(k>=length(x)) rep(NA_real_,length(x)) else c(rep(NA_real_,k),head(x,-k))
segment_id <- cumsum(c(1L,as.integer(diff(dat$time)>CONFIG$max_gap_min)))
causal_rate <- function(x,t,k=1L) {
  dt <- t-lagx(t,k); y <- (x-lagx(x,k))/dt
  crossing <- is.na(lagx(segment_id,k)) | segment_id!=lagx(segment_id,k)
  y[!is.finite(y)|!is.finite(dt)|dt<=0|dt>CONFIG$max_gap_min*k|crossing] <- NA_real_
  y
}
for(nm in c('temp','pressure','top','side','bottom','gas','shield')) {
  for(k in c(1L,3L,8L)) {
    v<-lagx(dat[[nm]],k)
    v[is.na(lagx(segment_id,k)) | segment_id!=lagx(segment_id,k)]<-NA_real_
    dat[[paste0(nm,'_lag',k)]]<-v
  }
}
for(nm in c('temp','pressure')) for(k in c(1L,3L,8L))
  dat[[paste0(nm,'_rate',k)]] <- causal_rate(dat[[nm]],dat$time,k)
dat$temp_minus_gas <- dat$temp-dat$gas
dat$temp_minus_shield <- dat$temp-dat$shield
dat$top_minus_bottom <- dat$top-dat$bottom
dat$pressure_per_kelvin <- ifelse(is.finite(dat$gas) & dat$gas > -273.14,
                                    dat$pressure/(dat$gas+273.15),NA_real_)
# No absolute time feature: avoid a model simply memorizing experimental clock.
trend_delta <- function(target,h,ids) {
  rate <- dat[[paste0(target,'_rate8')]][ids]
  rate3 <- dat[[paste0(target,'_rate3')]][ids]
  rate1 <- dat[[paste0(target,'_rate1')]][ids]
  rate[!is.finite(rate)] <- rate3[!is.finite(rate)]
  rate[!is.finite(rate)] <- rate1[!is.finite(rate)]
  rate[!is.finite(rate)] <- 0
  cap <- if(target=='temp') CONFIG$max_trend_rate_temp else CONFIG$max_trend_rate_pressure
  pmax(-cap,pmin(cap,rate))*h
}
features <- setdiff(names(dat),c('time','mode','temp_rate_instrument'))
features <- features[!grepl('^target_|^future_',features)]
future_index <- function(t,h,tol) {
  goal <- t+h; j <- findInterval(goal,t)
  exact <- j>0L & abs(t[pmax(1L,j)]-goal)<1e-8
  j[!exact] <- j[!exact]+1L
  ok <- j>=1L & j<=length(t)
  delta <- rep(NA_real_,length(t)); delta[ok] <- t[j[ok]]-goal[ok]
  j[!ok|!is.finite(delta)|delta< -1e-8|delta>tol] <- NA_integer_
  j
}
for(h in CONFIG$horizons) {
  j <- future_index(dat$time,h,CONFIG$tolerance_min)
  crossing <- !is.na(j) & segment_id[pmax(1L,ifelse(is.na(j),1L,j))]!=segment_id
  j[crossing] <- NA_integer_
  dat[[paste0('future_time_',h)]] <- dat$time[j]
  dat[[paste0('target_temp_',h)]] <- dat$temp[j]
  dat[[paste0('target_pressure_',h)]] <- dat$pressure[j]
}
n <- nrow(dat)
a <- floor(n*CONFIG$train_frac); b <- floor(n*(CONFIG$train_frac+CONFIG$validation_frac))
if(a<300 || b-a<100 || n-b<100) stopmsg('Not enough samples for chronological split.')
train_end_time <- dat$time[a]; val_end_time <- dat$time[b]
partition <- rep('test',n); partition[seq_len(a)] <- 'train'; partition[(a+1L):b] <- 'validation'
writecsv(data.frame(time=dat$time,partition=partition),'chronological_split.csv')
shift_vars<-intersect(c('temp','pressure','temp_rate1','temp_rate3','temp_rate8',
                        'pressure_rate1','pressure_rate3','pressure_rate8',
                        'top','side','bottom','gas','shield'),names(dat))
shift_detail<-list()
for(part in c('train','validation','test')) for(nm in shift_vars) {
  z<-dat[[nm]][partition==part];z<-z[is.finite(z)]
  if(!length(z)) next
  shift_detail[[length(shift_detail)+1L]]<-data.frame(
    partition=part,feature=nm,n=length(z),mean=mean(z),sd=sd(z),
    p05=as.numeric(quantile(z,.05)),median=median(z),
    p95=as.numeric(quantile(z,.95)),minimum=min(z),maximum=max(z))
}
writecsv(do.call(rbind,shift_detail),'chronological_feature_distribution_shift.csv')

fit_pre <- function(X) {
  med <- vapply(X,function(z) {v<-z[is.finite(z)];if(length(v)) median(v) else NA_real_},numeric(1))
  keep <- names(med)[is.finite(med)]
  if(!length(keep)) stopmsg('All features missing in training.')
  spread <- vapply(X[keep],function(z) {v<-z[is.finite(z)];if(length(v)>1) sd(v) else 0},numeric(1))
  keep <- keep[is.finite(spread)&spread>1e-10]
  if(!length(keep)) stopmsg('All features constant in training.')
  med <- med[keep]
  m <- as.matrix(X[,keep,drop=FALSE]); storage.mode(m)<-'double'
  for(j in seq_along(keep)) m[!is.finite(m[,j]),j] <- med[j]
  mu <- colMeans(m); sdv <- apply(m,2,sd); sdv[!is.finite(sdv)|sdv<1e-10]<-1
  list(keep=keep,med=med,mu=mu,sd=sdv)
}
apply_pre <- function(X,p,scale=FALSE) {
  m <- as.matrix(X[,p$keep,drop=FALSE]);storage.mode(m)<-'double'
  for(j in seq_along(p$keep)) m[!is.finite(m[,j]),j]<-p$med[j]
  if(scale) m <- sweep(sweep(m,2,p$mu,'-'),2,p$sd,'/')
  m
}
cv_splits <- function(ids,future_time,k) {
  ids <- sort(unique(ids)); m <- length(ids)
  if(m < 300L) return(list())
  k <- max(2L,as.integer(k))
  starts <- unique(as.integer(floor(m*seq(0.40,0.75,length.out=k))))
  width <- max(45L,as.integer(floor(m*0.12)))
  out <- list()
  for(e in starts) {
    last <- min(m,e+width)
    if(last-e < 40L) next
    tr <- ids[seq_len(e)]
    va <- ids[seq.int(e+1L,last)]
    tr <- tr[is.finite(future_time[tr]) &
             future_time[tr] < dat$time[min(va)]]
    va <- va[is.finite(future_time[va])]
    if(length(tr)>=150L && length(va)>=40L)
      out[[length(out)+1L]] <- list(train=tr,val=va)
  }
  out
}
make_seq <- function(X,ids,lookback) {
  arr <- array(0,dim=c(length(ids),lookback,ncol(X)))
  for(i in seq_along(ids)) {
    rr <- (ids[i]-lookback+1L):ids[i]
    if(min(rr)<1L) stopmsg('LSTM sequence index before first row.')
    arr[i,,] <- X[rr,,drop=FALSE]
  }
  arr
}
make_grid <- function(name, p) {
  if(name=='Random Forest') {
    base <- list(mtry_fraction=.6,min_node=5L,trees=400L,sample_fraction=1)
    candidates <- list(base,
      list(mtry_fraction=.35,min_node=5L,trees=500L,sample_fraction=.85),
      list(mtry_fraction=.8,min_node=5L,trees=500L,sample_fraction=.85),
      list(mtry_fraction=.5,min_node=10L,trees=500L,sample_fraction=.8),
      list(mtry_fraction=.7,min_node=15L,trees=500L,sample_fraction=.8),
      list(mtry_fraction=.35,min_node=20L,trees=500L,sample_fraction=.7),
      list(mtry_fraction=.8,min_node=10L,trees=500L,sample_fraction=.7),
      list(mtry_fraction=.5,min_node=3L,trees=500L,sample_fraction=.9))
  } else if(name %in% c('XGBoost','Trend residual XGBoost')) {
    base <- list(nrounds=220L,eta=.05,depth=3L,min_child_weight=1,
                 subsample=.85,colsample=.85,lambda=1,alpha=0,gamma=0)
    candidates <- list(base,
      modifyList(base,list(nrounds=350L,eta=.025,depth=2L,min_child_weight=3,lambda=5)),
      modifyList(base,list(nrounds=350L,eta=.025,depth=3L,min_child_weight=5,lambda=5)),
      modifyList(base,list(nrounds=500L,eta=.015,depth=2L,min_child_weight=8,lambda=10)),
      modifyList(base,list(nrounds=300L,eta=.03,depth=4L,min_child_weight=5,subsample=.7,colsample=.7)),
      modifyList(base,list(nrounds=450L,eta=.02,depth=3L,min_child_weight=10,lambda=10,alpha=.1)),
      modifyList(base,list(nrounds=250L,eta=.04,depth=2L,min_child_weight=2,gamma=.1)),
      modifyList(base,list(nrounds=400L,eta=.02,depth=4L,min_child_weight=8,lambda=8,gamma=.1)),
      modifyList(base,list(nrounds=200L,eta=.05,depth=2L,min_child_weight=10,lambda=15)),
      modifyList(base,list(nrounds=350L,eta=.03,depth=3L,min_child_weight=3,alpha=.5)))
  } else if(name=='LightGBM') {
    base <- list(nrounds=200L,lr=.05,leaves=15L,min_leaf=25L,
                 feature_fraction=.85,bagging_fraction=.85,lambda_l2=1)
    candidates <- list(base,
      modifyList(base,list(nrounds=350L,lr=.025,leaves=7L,min_leaf=40L,lambda_l2=5)),
      modifyList(base,list(nrounds=400L,lr=.02,leaves=15L,min_leaf=50L,lambda_l2=10)),
      modifyList(base,list(nrounds=300L,lr=.03,leaves=31L,min_leaf=50L,lambda_l2=10)),
      modifyList(base,list(nrounds=500L,lr=.015,leaves=7L,min_leaf=80L,lambda_l2=15)),
      modifyList(base,list(nrounds=350L,lr=.025,leaves=15L,min_leaf=70L,
                           feature_fraction=.7,bagging_fraction=.7,lambda_l2=5)),
      modifyList(base,list(nrounds=250L,lr=.04,leaves=7L,min_leaf=30L,lambda_l2=3)),
      modifyList(base,list(nrounds=400L,lr=.02,leaves=31L,min_leaf=80L,lambda_l2=15)))
  } else if(name=='LSTM') {
    candidates <- as.list(CONFIG$lstm_units)
  } else stop('Unknown model grid')
  if(name=='Random Forest') {
    candidates <- c(candidates, list(
      list(mtry_fraction=.25,min_node=30L,trees=700L,sample_fraction=.7),
      list(mtry_fraction=.5,min_node=30L,trees=700L,sample_fraction=.75),
      list(mtry_fraction=.7,min_node=40L,trees=700L,sample_fraction=.65),
      list(mtry_fraction=.35,min_node=50L,trees=800L,sample_fraction=.7)))
  }
  if(name %in% c('XGBoost','Trend residual XGBoost')) {
    candidates <- c(candidates, list(
      modifyList(base,list(nrounds=650L,eta=.01,depth=2L,min_child_weight=15,lambda=20,alpha=1)),
      modifyList(base,list(nrounds=500L,eta=.02,depth=2L,min_child_weight=20,lambda=30,subsample=.7)),
      modifyList(base,list(nrounds=350L,eta=.025,depth=3L,min_child_weight=15,lambda=20,gamma=.5)),
      modifyList(base,list(nrounds=500L,eta=.015,depth=2L,min_child_weight=5,lambda=20,alpha=2))))
  }
  if(name=='LightGBM') {
    candidates <- c(candidates, list(
      modifyList(base,list(nrounds=600L,lr=.01,leaves=7L,min_leaf=100L,lambda_l2=20)),
      modifyList(base,list(nrounds=500L,lr=.015,leaves=7L,min_leaf=120L,lambda_l2=30)),
      modifyList(base,list(nrounds=450L,lr=.02,leaves=15L,min_leaf=100L,lambda_l2=20)),
      modifyList(base,list(nrounds=350L,lr=.03,leaves=7L,min_leaf=70L,lambda_l2=20))))
  }
  if(CONFIG$quick) candidates <- candidates[seq_len(min(2L,length(candidates)))]
  candidates[seq_len(min(length(candidates),CONFIG$tuning_budget))]
}
param_string <- function(p) {
  if(!is.list(p)) return(as.character(p))
  paste(vapply(names(p),function(n) paste0(n,'=',p[[n]]),character(1)),collapse=';')
}
model_fit <- function(name,X,y,par,ids_global=NULL,pre=NULL,rawX=NULL) {
  if(name=='Random Forest') {
    mtry<-max(1L,min(ncol(X),as.integer(ceiling(ncol(X)*par$mtry_fraction))))
    d<-as.data.frame(X);d$.y<-y
    return(ranger::ranger(.y~.,data=d,num.trees=if(CONFIG$quick) 100L else par$trees,
      mtry=mtry,min.node.size=par$min_node,sample.fraction=par$sample_fraction,
      replace=FALSE,seed=CONFIG$seed,num.threads=CONFIG$cores))
  }
  if(name %in% c('XGBoost','Trend residual XGBoost')) {
    dm<-xgboost::xgb.DMatrix(X,label=y)
    return(xgboost::xgb.train(params=list(objective='reg:squarederror',eta=par$eta,
      max_depth=par$depth,min_child_weight=par$min_child_weight,
      subsample=par$subsample,colsample_bytree=par$colsample,
      lambda=par$lambda,alpha=par$alpha,gamma=par$gamma,
      nthread=CONFIG$cores,seed=CONFIG$seed),data=dm,
      nrounds=if(CONFIG$quick) 60L else par$nrounds,verbose=0))
  }
  if(name=='LightGBM') {
    if(!HAS_LGB) stop('lightgbm not installed')
    d<-lightgbm::lgb.Dataset(data=X,label=y)
    return(lightgbm::lgb.train(params=list(objective='regression',metric='l2',
      learning_rate=par$lr,num_leaves=par$leaves,min_data_in_leaf=par$min_leaf,
      feature_fraction=par$feature_fraction,bagging_fraction=par$bagging_fraction,
      bagging_freq=1L,lambda_l2=par$lambda_l2,
      num_threads=CONFIG$cores,verbosity=-1L,seed=CONFIG$seed),data=d,
      nrounds=if(CONFIG$quick) 60L else par$nrounds,verbose=-1L))
  }
  if(name=='LSTM') {
    if(!HAS_KERAS) stop('keras3 not installed')
    keras3::clear_session()
    keras3::set_random_seed(CONFIG$seed)
    xx<-make_seq(rawX,ids_global,CONFIG$lookback)
    model<-keras3::keras_model_sequential(input_shape=c(CONFIG$lookback,dim(xx)[3])) |>
      keras3::layer_lstm(units=as.integer(par),dropout=0.25,
                         recurrent_dropout=0.0) |>
      keras3::layer_dense(units=1)
    model |> keras3::compile(optimizer=keras3::optimizer_adam(learning_rate=.0005),loss='mse')
    model |> keras3::fit(xx,y,epochs=CONFIG$lstm_epochs,batch_size=CONFIG$lstm_batch,
                         validation_split=0,shuffle=FALSE,verbose=0)
    return(model)
  }
  stop('Unknown model')
}

model_predict <- function(name,fit,X,ids_global=NULL,rawX=NULL) {
  if(name=='Random Forest') return(as.numeric(predict(fit,data=as.data.frame(X))$predictions))
  if(name %in% c('XGBoost','Trend residual XGBoost')) return(as.numeric(predict(fit,xgboost::xgb.DMatrix(X))))
  if(name=='LightGBM') return(as.numeric(predict(fit,X)))
  if(name=='LSTM') return(as.numeric(stats::predict(fit,make_seq(rawX,ids_global,CONFIG$lookback),verbose=0)))
  stop('Unknown model')
}
metrics <- function(obs,pred) {
  ok<-is.finite(obs)&is.finite(pred);obs<-obs[ok];pred<-pred[ok]
  if(length(obs)<2) return(setNames(rep(NA_real_,8),c('MAE','RMSE','MSE','MAPE','sMAPE','R2','Bias','MaxAE')))
  e<-pred-obs; den<-pmax(abs(obs),1e-8)
  c(MAE=mean(abs(e)),RMSE=sqrt(mean(e^2)),MSE=mean(e^2),
    MAPE=mean(abs(e)/den)*100,sMAPE=mean(2*abs(e)/pmax(abs(obs)+abs(pred),1e-8))*100,
    R2=if(sd(obs)>0) 1-sum(e^2)/sum((obs-mean(obs))^2) else NA_real_,
    Bias=mean(e),MaxAE=max(abs(e)))
}
# Empirical residual radius from the validation-selected forecast. This is a
# descriptive uncertainty band, NOT a formal conformal guarantee: the final
# model is refit on train+validation, and serial dependence/regime shift remain.
empirical_residual_radius <- function(residuals, level=0.90) {
  z<-abs(residuals[is.finite(residuals)]); n<-length(z)
  if(n<30L) return(NA_real_)
  as.numeric(stats::quantile(z,probs=level,names=FALSE,type=1,na.rm=TRUE))
}
fit_target <- function(name,y,ids,target,h) {
  if(name=='Trend residual XGBoost') y[ids]-trend_delta(target,h,ids) else y[ids]
}
reconstruct_change <- function(name,pred,ids,target,h) {
  if(name=='Trend residual XGBoost') pred+trend_delta(target,h,ids) else pred
}
calibrate_change <- function(name,pred,alpha,ids,target,h) {
  if(name=='Trend residual XGBoost')
    trend_delta(target,h,ids)+alpha*(pred-trend_delta(target,h,ids))
  else alpha*pred
}
event_counts <- function(actual_change,predicted_change,event_cut,alarm_cut) {
  truth <- is.finite(actual_change) & actual_change >= event_cut
  alarm <- is.finite(predicted_change) & predicted_change >= alarm_cut
  tp <- sum(truth & alarm); fp <- sum(!truth & alarm)
  fn <- sum(truth & !alarm); tn <- sum(!truth & !alarm)
  c(TP=tp,FP=fp,FN=fn,TN=tn,
    precision=if(tp+fp>0) tp/(tp+fp) else 0,
    recall=if(tp+fn>0) tp/(tp+fn) else 0,
    F1=if(2*tp+fp+fn>0) 2*tp/(2*tp+fp+fn) else 0)
}
select_alarm_cutoff <- function(y,pred,event_cut) {
  if(!is.finite(event_cut) || sum(is.finite(pred))<40L)
    return(list(cut=NA_real_,stats=rep(NA_real_,7),feasible=FALSE))
  candidates <- unique(c(event_cut*CONFIG$event_threshold_grid,event_cut))
  results <- lapply(candidates,function(z) event_counts(y,pred,event_cut,z))
  rec <- vapply(results,function(z) z['recall'],numeric(1))
  prec <- vapply(results,function(z) z['precision'],numeric(1))
  f1 <- vapply(results,function(z) z['F1'],numeric(1))
  feasible <- which(rec>=CONFIG$event_min_recall & prec>=CONFIG$event_min_precision)
  if(length(feasible)) {
    best <- feasible[order(-f1[feasible],-prec[feasible],candidates[feasible])][1]
  } else {
    best <- order(-rec,-f1,candidates)[1]
  }
  list(cut=candidates[best],stats=results[[best]],feasible=length(feasible)>0)
}
event_aware_splits <- function(ids,future_time,event_label,k) {
  ids <- sort(unique(ids)); m <- length(ids)
  if(m < 300L) return(list())
  k <- max(2L,as.integer(k))
  width <- max(60L,as.integer(floor(m*0.10)))
  start_positions <- unique(as.integer(seq(floor(m*0.35),m-width,length.out=max(30L,k*15L))))
  possible <- list()
  for(e in start_positions) {
    if(e < 150L || e+width>m) next
    assess <- ids[seq.int(e+1L,e+width)]
    train <- ids[seq_len(e)]
    train <- train[is.finite(future_time[train]) & future_time[train]<dat$time[min(assess)]]
    assess <- assess[is.finite(future_time[assess])]
    if(length(train)<150L || length(assess)<40L) next
    npos <- sum(event_label[assess]==1L,na.rm=TRUE)
    nneg <- sum(event_label[assess]==0L,na.rm=TRUE)
    tpos <- sum(event_label[train]==1L,na.rm=TRUE)
    tneg <- sum(event_label[train]==0L,na.rm=TRUE)
    if(npos<CONFIG$event_cv_min_positive || nneg<CONFIG$event_cv_min_negative ||
       tpos<CONFIG$classifier_min_train_events || tneg<CONFIG$classifier_min_train_events) next
    possible[[length(possible)+1L]] <- list(train=train,val=assess,
      events=npos,non_events=nneg,start=min(assess),end=max(assess))
  }
  if(!length(possible)) return(list())
  out <- list(); last_end <- -Inf
  for(sp in possible) {
    if(sp$start<=last_end) next
    out[[length(out)+1L]] <- sp
    last_end <- sp$end
    if(length(out)>=k) break
  }
  out
}
classifier_grid <- list(
  list(max_depth=2L,eta=0.04,nrounds=120L,min_child_weight=8,subsample=0.85,colsample_bytree=0.85),
  list(max_depth=3L,eta=0.035,nrounds=180L,min_child_weight=12,subsample=0.8,colsample_bytree=0.8),
  list(max_depth=2L,eta=0.025,nrounds=240L,min_child_weight=18,subsample=0.9,colsample_bytree=0.9)
)
classifier_fit <- function(X,label,par) {
  stopifnot(length(unique(label))==2L)
  ratio <- sum(label==0)/max(1,sum(label==1))
  xgboost::xgb.train(params=list(objective='binary:logistic',eval_metric='logloss',
    max_depth=par$max_depth,eta=par$eta,min_child_weight=par$min_child_weight,
    subsample=par$subsample,colsample_bytree=par$colsample_bytree,
    scale_pos_weight=min(30,ratio),nthread=CONFIG$cores),
    data=xgboost::xgb.DMatrix(X,label=as.numeric(label)),
    nrounds=par$nrounds,verbose=0)
}
classifier_predict <- function(fit,X) as.numeric(predict(fit,xgboost::xgb.DMatrix(X)))
classification_counts <- function(truth,prob,cut) {
  alarm <- prob>=cut
  tp<-sum(truth & alarm);fp<-sum(!truth & alarm)
  fn<-sum(truth & !alarm);tn<-sum(!truth & !alarm)
  data.frame(TP=tp,FP=fp,FN=fn,TN=tn,
    precision=if(tp+fp) tp/(tp+fp) else 0,
    recall=if(tp+fn) tp/(tp+fn) else 0,
    F1=if(2*tp+fp+fn) 2*tp/(2*tp+fp+fn) else 0,
    event_prevalence=mean(truth),alarm_fraction=mean(alarm))
}
choose_classifier_threshold <- function(truth,prob) {
  grid<-CONFIG$classifier_threshold_grid
  rows<-do.call(rbind,lapply(grid,function(z) {
    q<-classification_counts(truth,prob,z)
    data.frame(probability_threshold=z,q)
  }))
  feasible<-which(rows$recall>=CONFIG$event_min_recall &
                  rows$precision>=CONFIG$event_min_precision)
  if(!length(feasible)) return(list(cut=NA_real_,qualified=FALSE,stats=rows[which.max(rows$F1),]))
  j<-feasible[order(-rows$F1[feasible],-rows$precision[feasible],grid[feasible])][1]
  list(cut=grid[j],qualified=TRUE,stats=rows[j,])
}
rolling_baseline_rows<-list(); classifier_cv_rows<-list()
classifier_validation_rows<-list(); classifier_test_rows<-list()
classifier_status_rows<-list(); classifier_test_predictions<-list()
classifier_shift_rows<-list(); event_fold_rows<-list(); classifier_fold_rows<-list()
regime_rows<-list(); event_rows<-list()
allpred<-list(); allmet<-list(); tuneaudit<-list(); fits<-list(); fitmeta<-list(); selections<-list(); calibration_audit<-list(); interval_rows<-list()
validation_event_rows<-list(); alarm_choices<-list(); generalization_rows<-list(); baseline_audit<-list()
models<-c('Random Forest','XGBoost','LightGBM','LSTM','Trend residual XGBoost','Ensemble')

if(!HAS_LGB) logmsg('LightGBM unavailable; install package lightgbm to include it.')
if(!HAS_KERAS) logmsg('LSTM unavailable; install keras3 and configure TensorFlow backend.')
for(target in c('temp','pressure')) for(h in CONFIG$horizons) {
  key<-paste(target,h,sep='_'); logmsg('TARGET: ',key)
  yabs<-dat[[paste0('target_',target,'_',h)]]
  ft<-dat[[paste0('future_time_',h)]]
  y<-yabs-dat[[target]]
  eligible<-which(is.finite(y)&is.finite(ft)&seq_len(n)>=CONFIG$lookback)
  contiguous<-which(seq_len(n)>=CONFIG$lookback &
    segment_id==lagx(segment_id,CONFIG$lookback-1L))
  eligible<-intersect(eligible,contiguous)
  tr<-eligible[eligible<=a & ft[eligible]<dat$time[a+1L]]
  va<-eligible[eligible>a & eligible<=b & ft[eligible]<dat$time[b+1L]]
  te<-eligible[eligible>b]
  dev<-sort(c(tr,va))
  if(!length(tr) || !length(va) || !length(te)) {logmsg('SKIP ',key,': empty partition');next}
  stopifnot(all(ft[tr]<dat$time[a+1L]),
            all(ft[va]<dat$time[b+1L]),
            max(tr)<min(va),max(va)<min(te))
  positive_train_change<-y[tr][is.finite(y[tr]) & y[tr]>0]
  event_threshold<-if(length(positive_train_change)>=CONFIG$min_event_train_n)
    as.numeric(stats::quantile(positive_train_change,CONFIG$event_quantile,
                               names=FALSE)) else Inf
  if(length(tr)<180 || length(va)<40 || length(te)<40) {
    logmsg('SKIP ',key,': insufficient valid horizon-aligned split rows');next
  }
  splits<-cv_splits(tr,ft,CONFIG$cv_folds)
  if(!length(splits)) {logmsg('SKIP ',key,': no CV folds');next}
  for(fold in seq_along(splits)) {
    sp<-splits[[fold]]
    for(nm in c('Persistence','Causal trend')) {
      pp<-if(nm=='Persistence') rep(0,length(sp$val)) else trend_delta(target,h,sp$val)
      rolling_baseline_rows[[length(rolling_baseline_rows)+1L]]<-data.frame(
        target=target,horizon=h,fold=fold,baseline=nm,
        training_n=length(sp$train),assessment_n=length(sp$val),
        assessment_start=min(dat$time[sp$val]),assessment_end=max(dat$time[sp$val]),
        RMSE=sqrt(mean((pp-y[sp$val])^2)),MAE=mean(abs(pp-y[sp$val])))
    }
  }
make_episodes <- function(origin_time, flags, segment, gap_min, min_obs=2L) {
  ix <- which(as.logical(flags) & is.finite(origin_time))
  if(!length(ix)) return(data.frame(episode=integer(),start=numeric(),end=numeric(),n=integer()))
  groups <- cumsum(c(1L, as.integer(diff(ix)>1L |
    diff(origin_time[ix])>gap_min | segment[ix[-1L]]!=segment[ix[-length(ix)]])))
  z <- split(ix,groups)
  z <- Filter(function(k) length(k)>=min_obs,z)
  if(!length(z)) return(data.frame(episode=integer(),start=numeric(),end=numeric(),n=integer()))
  do.call(rbind,lapply(seq_along(z),function(i) data.frame(
    episode=i,start=origin_time[min(z[[i]])],end=origin_time[max(z[[i]])],
    n=length(z[[i]]))))
}
# The event onset proxy is the FIRST positive future-change label's future time.
# This is not an experimentally verified onset of thermal runaway.
evaluate_episodes <- function(origin_time,future_time,truth,alarm,segment,h) {
  gap <- CONFIG$episode_merge_gap_min
  ev <- make_episodes(origin_time,truth,segment,gap,CONFIG$episode_min_observations)
  al <- make_episodes(origin_time,alarm,segment,gap,CONFIG$episode_min_observations)
  ev$onset_proxy <- vapply(ev$start,function(t) {
    ix <- which(truth & origin_time>=t & origin_time<=t+1e-8)
    if(length(ix)) min(future_time[ix],na.rm=TRUE) else NA_real_
  },numeric(1))
  matched <- rep(FALSE,nrow(al)); lead <- numeric(); match_rows <- list()
  for(i in seq_len(nrow(ev))) {
    onset <- ev$onset_proxy[i]
    if(!is.finite(onset)) next
    choices <- which(!matched & al$start <= onset-CONFIG$episode_min_lead_min &
      al$start >= onset-h*CONFIG$episode_max_lead_multiplier)
    if(!length(choices)) next
    j <- choices[which.min(al$start[choices])]
    matched[j] <- TRUE
    lead <- c(lead,onset-al$start[j])
    match_rows[[length(match_rows)+1L]] <- data.frame(
      event_episode=i,alarm_episode=j,event_onset_proxy=onset,
      alarm_start=al$start[j],lead_time_min=onset-al$start[j])
  }
  tp <- length(lead); fn <- nrow(ev)-tp; fp <- nrow(al)-sum(matched)
  summary <- data.frame(true_episodes=nrow(ev),alarm_episodes=nrow(al),
    detected_episodes=tp,missed_episodes=fn,false_alarm_episodes=fp,
    episode_precision=if(tp+fp>0) tp/(tp+fp) else NA_real_,
    episode_recall=if(tp+fn>0) tp/(tp+fn) else NA_real_,
    episode_F1=if(2*tp+fp+fn>0) 2*tp/(2*tp+fp+fn) else NA_real_,
    median_lead_min=if(length(lead)) median(lead) else NA_real_,
    min_lead_min=if(length(lead)) min(lead) else NA_real_,
    max_lead_min=if(length(lead)) max(lead) else NA_real_,
    false_alarm_episodes_per_1000_min=if(diff(range(origin_time))>0)
      1000*fp/diff(range(origin_time)) else NA_real_)
  list(summary=summary,events=ev,alarms=al,
       matches=if(length(match_rows)) do.call(rbind,match_rows) else data.frame())
}

episode_fold_metrics <- function(fold_predictions,cut,h) {
  parts <- lapply(fold_predictions,function(fp) {
    evaluate_episodes(dat$time[fp$ids],ft[fp$ids],
      evt[fp$ids]==1L,fp$prob>=cut,segment_id[fp$ids],h)$summary
  })
  z <- do.call(rbind,parts)
  true_n <- sum(z$true_episodes,na.rm=TRUE)
  detected <- sum(z$detected_episodes,na.rm=TRUE)
  false_alarm <- sum(z$false_alarm_episodes,na.rm=TRUE)
  missed <- sum(z$missed_episodes,na.rm=TRUE)
  precision <- if(detected+false_alarm>0) detected/(detected+false_alarm) else 0
  recall <- if(detected+missed>0) detected/(detected+missed) else 0
  f1 <- if(2*detected+false_alarm+missed>0)
    2*detected/(2*detected+false_alarm+missed) else 0
  list(true_episodes=true_n,detected_episodes=detected,
       false_alarm_episodes=false_alarm,missed_episodes=missed,
       precision=precision,recall=recall,F1=f1,folds=z)
}
choose_episode_classifier_threshold <- function(fold_predictions,h) {
  grid <- CONFIG$classifier_threshold_grid
  rows <- lapply(grid,function(cut) {
    z <- episode_fold_metrics(fold_predictions,cut,h)
    data.frame(probability_threshold=cut,
      OOF_true_episodes=z$true_episodes,
      OOF_detected_episodes=z$detected_episodes,
      OOF_false_alarm_episodes=z$false_alarm_episodes,
      OOF_missed_episodes=z$missed_episodes,
      OOF_episode_precision=z$precision,
      OOF_episode_recall=z$recall,OOF_episode_F1=z$F1)
  })
  tab <- do.call(rbind,rows)
  feasible <- which(tab$OOF_episode_recall>=CONFIG$episode_alarm_min_recall &
                    tab$OOF_episode_precision>=CONFIG$episode_alarm_min_precision)
  pool <- if(length(feasible)) feasible else seq_len(nrow(tab))
  j <- if(length(feasible))
    pool[order(-tab$OOF_episode_F1[pool],
               -tab$OOF_episode_precision[pool],
               -tab$probability_threshold[pool])][1]
  else
    pool[order(-tab$OOF_episode_recall[pool],
               -tab$OOF_episode_F1[pool],
               -tab$OOF_episode_precision[pool],
               -tab$probability_threshold[pool])][1]
  list(cut=tab$probability_threshold[j],qualified=length(feasible)>0,
       stats=tab[j,,drop=FALSE],table=tab)
}
  # Validation is a qualification gate, not a tuning set. Test labels are audit-only.
  if(is.finite(event_threshold)) {
    evt<-as.integer(y>=event_threshold)
    event_n_train<-sum(evt[tr]); event_n_val<-sum(evt[va]); event_n_test<-sum(evt[te])
    classifier_status<-'NO_QUALIFYING_DETECTOR'
    diagnostic_candidate<-NA_integer_; diagnostic_cut<-NA_real_
    qualified_candidate<-NA_integer_; qualified_cut<-NA_real_
    reason<-'INSUFFICIENT_TRAINING_EVENTS'
    event_splits<-event_aware_splits(tr,ft,evt,CONFIG$cv_folds)
    for(fi in seq_along(event_splits)) {
      sp<-event_splits[[fi]]
      event_fold_rows[[length(event_fold_rows)+1L]]<-data.frame(
        target=target,horizon=h,fold=fi,training_n=length(sp$train),
        assessment_n=length(sp$val),assessment_events=sp$events,
        assessment_non_events=sp$non_events,
        assessment_start=min(dat$time[sp$val]),
        assessment_end=max(dat$time[sp$val]))
    }
    if(event_n_train>=CONFIG$classifier_min_train_events &&
       length(tr)-event_n_train>=CONFIG$classifier_min_train_events) {
      reason<-'NO_EVENT_AWARE_FOLDS'
      if(length(event_splits)>=CONFIG$event_cv_min_qualified_folds) {
        candidate_rows<-list(); stored_folds<-list()
        for(ci in seq_along(classifier_grid)) {
          oo_ids<-integer(); oo_prob<-numeric(); fold_predictions<-list()
          for(fi in seq_along(event_splits)) {
            sp<-event_splits[[fi]]
            pred<-tryCatch({
              pp<-fit_pre(dat[sp$train,features,drop=FALSE])
              xx<-apply_pre(dat[sp$train,features,drop=FALSE],pp)
              xv<-apply_pre(dat[sp$val,features,drop=FALSE],pp)
              ff<-classifier_fit(xx,evt[sp$train],classifier_grid[[ci]])
              classifier_predict(ff,xv)
            },error=function(e){logmsg('Event-aware CV error ',key,': ',conditionMessage(e));NULL})
            if(!is.null(pred) && length(pred)==length(sp$val) && all(is.finite(pred))) {
              oo_ids<-c(oo_ids,sp$val); oo_prob<-c(oo_prob,pred)
              fold_predictions[[length(fold_predictions)+1L]]<-list(fold=fi,ids=sp$val,prob=pred)
            }
          }
          if(length(fold_predictions)<CONFIG$event_cv_min_qualified_folds ||
             length(oo_ids)<80L || sum(evt[oo_ids])<CONFIG$event_cv_min_positive) next
          zz<-choose_episode_classifier_threshold(fold_predictions,h)
          cut<-zz$cut
          if(!is.finite(cut)) next
          fold_rows<-lapply(fold_predictions,function(fp) {
            point_mm<-classification_counts(evt[fp$ids]==1L,fp$prob,cut)
            ep<-evaluate_episodes(dat$time[fp$ids],ft[fp$ids],
              evt[fp$ids]==1L,fp$prob>=cut,segment_id[fp$ids],h)$summary
            data.frame(target=target,horizon=h,candidate=ci,fold=fp$fold,
              probability_threshold=cut,assessment_n=length(fp$ids),
              assessment_event_points=sum(evt[fp$ids]),
              point_precision=point_mm$precision,point_recall=point_mm$recall,
              point_F1=point_mm$F1,
              true_episodes=ep$true_episodes,
              detected_episodes=ep$detected_episodes,
              false_alarm_episodes=ep$false_alarm_episodes,
              missed_episodes=ep$missed_episodes,
              episode_precision=ep$episode_precision,
              episode_recall=ep$episode_recall,
              episode_F1=ep$episode_F1,
              fold_qualified=is.finite(ep$episode_recall) &&
                is.finite(ep$episode_precision) &&
                ep$episode_recall>=CONFIG$episode_alarm_min_recall &&
                ep$episode_precision>=CONFIG$episode_alarm_min_precision)
          })
          fold_tab<-do.call(rbind,fold_rows)
          classifier_fold_rows[[length(classifier_fold_rows)+1L]]<-fold_tab
          fraction<-mean(fold_tab$fold_qualified)
          stable<-sum(fold_tab$fold_qualified)>=CONFIG$event_cv_min_qualified_folds &&
                  fraction>=CONFIG$event_cv_min_fold_fraction
          candidate_rows[[length(candidate_rows)+1L]]<-data.frame(
            target=target,horizon=h,candidate=ci,OOF_n=length(oo_ids),
            OOF_event_points=sum(evt[oo_ids]),probability_threshold=cut,
            OOF_true_episodes=zz$stats$OOF_true_episodes,
            OOF_detected_episodes=zz$stats$OOF_detected_episodes,
            OOF_false_alarm_episodes=zz$stats$OOF_false_alarm_episodes,
            OOF_missed_episodes=zz$stats$OOF_missed_episodes,
            OOF_precision=zz$stats$OOF_episode_precision,
            OOF_recall=zz$stats$OOF_episode_recall,
            OOF_F1=zz$stats$OOF_episode_F1,OOF_qualified=zz$qualified,
            eligible_folds=nrow(fold_tab),qualified_folds=sum(fold_tab$fold_qualified),
            qualified_fold_fraction=fraction,fold_stability_qualified=stable)
        }
        if(length(candidate_rows)) {
          tab<-do.call(rbind,candidate_rows)
          classifier_cv_rows[[length(classifier_cv_rows)+1L]]<-tab
          diagnostic_index<-which.max(tab$OOF_F1)
          diagnostic_candidate<-tab$candidate[diagnostic_index]
          diagnostic_cut<-tab$probability_threshold[diagnostic_index]
          good<-which(tab$OOF_qualified & tab$fold_stability_qualified)
          reason<-'FAILED_OOF_OR_FOLD_STABILITY_GATE'
          if(length(good)) {
            chosen<-good[order(-tab$OOF_F1[good],-tab$qualified_fold_fraction[good],
                                -tab$OOF_precision[good])][1]
            candidate<-tab$candidate[chosen]; cut<-tab$probability_threshold[chosen]
            reason<-'VALIDATION_GATE_NOT_MET'
            vresult<-tryCatch({
              pp<-fit_pre(dat[tr,features,drop=FALSE])
              fit<-classifier_fit(apply_pre(dat[tr,features,drop=FALSE],pp),
                                  evt[tr],classifier_grid[[candidate]])
              classifier_predict(fit,apply_pre(dat[va,features,drop=FALSE],pp))
            },error=function(e){logmsg('Event validation error ',key,': ',conditionMessage(e));NULL})
            if(!is.null(vresult)) {
              vs<-classification_counts(evt[va]==1L,vresult,cut)
              ves<-evaluate_episodes(dat$time[va],ft[va],evt[va]==1L,
                vresult>=cut,segment_id[va],h)$summary
              vqual<-event_n_val>=CONFIG$classifier_min_validation_events &&
                ves$true_episodes>=1L &&
                is.finite(ves$episode_recall) &&
                is.finite(ves$episode_precision) &&
                ves$episode_recall>=CONFIG$episode_alarm_min_recall &&
                ves$episode_precision>=CONFIG$episode_alarm_min_precision
              classifier_validation_rows[[length(classifier_validation_rows)+1L]]<-data.frame(
                target=target,horizon=h,event_threshold=event_threshold,
                diagnostic_candidate=candidate,diagnostic_probability_threshold=cut,
                validation_n=length(va),validation_events=event_n_val,
                vs,validation_true_episodes=ves$true_episodes,
                validation_detected_episodes=ves$detected_episodes,
                validation_false_alarm_episodes=ves$false_alarm_episodes,
                validation_missed_episodes=ves$missed_episodes,
                validation_episode_precision=ves$episode_precision,
                validation_episode_recall=ves$episode_recall,
                validation_episode_F1=ves$episode_F1,
                validation_qualified=vqual)
              if(event_n_val<CONFIG$classifier_min_validation_events)
                reason<-'VALIDATION_HAS_TOO_FEW_POSITIVE_EVENTS'
              if(vqual) {
                final<-tryCatch({
                  pp<-fit_pre(dat[dev,features,drop=FALSE])
                  ff<-classifier_fit(apply_pre(dat[dev,features,drop=FALSE],pp),
                                     evt[dev],classifier_grid[[candidate]])
                  classifier_predict(ff,apply_pre(dat[te,features,drop=FALSE],pp))
                },error=function(e){logmsg('Event final fit error ',key,': ',conditionMessage(e));NULL})
                if(!is.null(final)) {
                  classifier_status<-'PASSED_EPISODE_VALIDATION_GATE_TEST_AUDIT_ONLY'
                  reason<-'PASSED_ALL_TRAINING_AND_VALIDATION_GATES'
                  qualified_candidate<-candidate; qualified_cut<-cut
                  tt<-classification_counts(evt[te]==1L,final,cut)
                  classifier_test_rows[[length(classifier_test_rows)+1L]]<-data.frame(
                    target=target,horizon=h,event_threshold=event_threshold,
                    candidate=candidate,probability_threshold=cut,
                    test_n=length(te),test_events=event_n_test,tt)
                  classifier_test_predictions[[length(classifier_test_predictions)+1L]]<-data.frame(
                    target=target,horizon=h,origin_time=dat$time[te],future_time=ft[te],
                    observed_event=evt[te],predicted_probability=final,
                    alarm=as.integer(final>=cut))
                  episode_result <- evaluate_episodes(dat$time[te],ft[te],
                    evt[te]==1L,final>=cut,segment_id[te],h)
                  if(!exists('episode_summary_rows',inherits=FALSE)) episode_summary_rows<-list()
                  if(!exists('episode_detail_rows',inherits=FALSE)) episode_detail_rows<-list()
                  episode_summary_rows[[length(episode_summary_rows)+1L]] <- cbind(
                    data.frame(target=target,horizon=h,candidate=candidate,
                      probability_threshold=cut,event_threshold=event_threshold),
                    episode_result$summary)
                  if(nrow(episode_result$matches))
                    episode_detail_rows[[length(episode_detail_rows)+1L]] <- cbind(
                      data.frame(target=target,horizon=h),episode_result$matches)
                } else reason<-'FINAL_FIT_FAILED'
              }
            } else reason<-'VALIDATION_FIT_FAILED'
          }
        } else reason<-'NO_VALID_OOF_CLASSIFIER_PREDICTIONS'
      }
    }
    classifier_status_rows[[length(classifier_status_rows)+1L]]<-data.frame(
      target=target,horizon=h,event_threshold=event_threshold,
      train_events=event_n_train,validation_events=event_n_val,
      test_events=event_n_test,eligible_event_folds=length(event_splits),
      status=classifier_status,reason=reason,
      selected_candidate=qualified_candidate,probability_threshold=qualified_cut,
      diagnostic_candidate=diagnostic_candidate,
      diagnostic_probability_threshold=diagnostic_cut)
  }

  selected<-list(); validation_preds<-list()
  for(name in setdiff(models,'Ensemble')) {
    if(name=='LightGBM'&&!HAS_LGB) next
    if(name=='LSTM'&&!HAS_KERAS) next
    grid<-make_grid(name,CONFIG); if(length(grid)<1L) next
    scores<-rep(NA_real_,length(grid))
    for(g in seq_along(grid)) {
      foldscore<-numeric()
      for(sp in splits) {
        result<-tryCatch({
          pre<-fit_pre(dat[sp$train,features,drop=FALSE]);
          Xtr<-apply_pre(dat[sp$train,features,drop=FALSE],pre)
          Xva<-apply_pre(dat[sp$val,features,drop=FALSE],pre)
          full<-apply_pre(dat[,features,drop=FALSE],pre,scale=TRUE)
          if(name=='LSTM') {Xtr<-full[sp$train,,drop=FALSE];Xva<-full[sp$val,,drop=FALSE]}
          fit<-model_fit(name,Xtr,fit_target(name,y,sp$train,target,h),grid[[g]],ids_global=sp$train,rawX=full)
          pred<-reconstruct_change(name,model_predict(name,fit,Xva,ids_global=sp$val,rawX=full),sp$val,target,h)
          sqrt(mean((pred-y[sp$val])^2))
        },error=function(e){logmsg('CV warning ',key,' ',name,': ',conditionMessage(e));NA_real_})
        if(is.finite(result)) foldscore<-c(foldscore,result)
      }
      if(length(foldscore)==length(splits)) scores[g]<-mean(foldscore)
      tuneaudit[[length(tuneaudit)+1L]]<-data.frame(target=target,horizon=h,
         model=name,param=param_string(grid[[g]]),cv_rmse=scores[g])
    }
    if(!any(is.finite(scores))) {logmsg('SKIP ',name,' ',key,': no successful CV fits');next}
    best_index<-which.min(replace(scores,!is.finite(scores),Inf))
    baseline_score<-scores[1L]
    if(is.finite(baseline_score) &&
       (baseline_score-scores[best_index])/max(baseline_score,1e-12) < CONFIG$min_cv_improvement)
      best_index<-1L
    oof_y<-numeric();oof_p<-numeric();oof_trend<-numeric()
    for(sp in splits) {
      rr<-tryCatch({
        pp<-fit_pre(dat[sp$train,features,drop=FALSE])
        full<-apply_pre(dat[,features,drop=FALSE],pp,scale=TRUE)
        xx<-apply_pre(dat[sp$train,features,drop=FALSE],pp)
        xv<-apply_pre(dat[sp$val,features,drop=FALSE],pp)
        if(name=='LSTM') {xx<-full[sp$train,,drop=FALSE];xv<-full[sp$val,,drop=FALSE]}
        ff<-model_fit(name,xx,fit_target(name,y,sp$train,target,h),grid[[best_index]],ids_global=sp$train,rawX=full)
        reconstruct_change(name,model_predict(name,ff,xv,ids_global=sp$val,rawX=full),sp$val,target,h)
      },error=function(e){logmsg('Calibration CV warning: ',conditionMessage(e));NULL})
      if(!is.null(rr) && length(rr)==length(sp$val) && all(is.finite(rr))) {
        oof_y<-c(oof_y,y[sp$val]);oof_p<-c(oof_p,rr);oof_trend<-c(oof_trend,trend_delta(target,h,sp$val))
      }
    }
    alpha<-1
    if(length(oof_y)>=80L) {
      loss<-vapply(CONFIG$shrink_grid,function(z) {p<-if(name=='Trend residual XGBoost') oof_trend+z*(oof_p-oof_trend) else z*oof_p; sqrt(mean((p-oof_y)^2))},numeric(1))
      k_alpha<-which.min(loss)
      if((loss[length(loss)]-loss[k_alpha])/max(loss[length(loss)],1e-12)>=CONFIG$min_cv_improvement)
        alpha<-CONFIG$shrink_grid[k_alpha]
    }
    calibration_audit[[length(calibration_audit)+1L]]<-data.frame(
      target=target,horizon=h,model=name,alpha=alpha,
      oof_n=length(oof_y),
      oof_rmse_raw=if(length(oof_y)) sqrt(mean((oof_p-oof_y)^2)) else NA_real_,
      oof_rmse_calibrated=if(length(oof_y)) sqrt(mean(((if(name=='Trend residual XGBoost') oof_trend+alpha*(oof_p-oof_trend) else alpha*oof_p)-oof_y)^2)) else NA_real_,
      oof_rmse_trend=if(length(oof_y)) sqrt(mean((oof_trend-oof_y)^2)) else NA_real_,
      oof_rmse_persistence=if(length(oof_y)) sqrt(mean(oof_y^2)) else NA_real_,
      selected_params=param_string(grid[[best_index]]))
    selected[[name]]<-list(untuned=grid[[1L]],tuned=grid[[best_index]],alpha=alpha)
  }
  if(!length(selected)) {logmsg('SKIP ',key,': no model available');next}
  val_score<-list()
  val_score[['Persistence__baseline']] <- sqrt(mean(y[va]^2))
  validation_preds[['Persistence__baseline']] <- rep(0,length(va))
  trend_val <- trend_delta(target,h,va)
  if(all(is.finite(trend_val)))
    val_score[['Causal trend__baseline']] <- sqrt(mean((trend_val-y[va])^2))
  if(all(is.finite(trend_val))) validation_preds[['Causal trend__baseline']] <- trend_val
  for(name in names(selected)) for(mode in c('untuned','tuned')) {
    result<-tryCatch({
      pre<-fit_pre(dat[tr,features,drop=FALSE]); full<-apply_pre(dat[,features,drop=FALSE],pre,scale=TRUE)
      Xtr<-apply_pre(dat[tr,features,drop=FALSE],pre)
      Xva<-apply_pre(dat[va,features,drop=FALSE],pre)
      if(name=='LSTM') {Xtr<-full[tr,,drop=FALSE];Xva<-full[va,,drop=FALSE]}
      fit<-model_fit(name,Xtr,fit_target(name,y,tr,target,h),selected[[name]][[mode]],ids_global=tr,rawX=full)
      pred<-reconstruct_change(name,model_predict(name,fit,Xva,ids_global=va,rawX=full),va,target,h)
      list(pred=pred,rmse=sqrt(mean((pred-y[va])^2)))
    },error=function(e){logmsg('Validation warning ',key,' ',name,' ',mode,': ',conditionMessage(e));NULL})
    if(!is.null(result)) {
      validation_preds[[paste(name,mode,sep='__')]]<-result$pred
      val_score[[paste(name,mode,sep='__')]]<-result$rmse
      if(mode=='tuned') {
        cp<-calibrate_change(name,result$pred,selected[[name]]$alpha,va,target,h)
        validation_preds[[paste(name,'calibrated',sep='__')]]<-cp
        val_score[[paste(name,'calibrated',sep='__')]]<-sqrt(mean((cp-y[va])^2))
      }
    }
  }
  enames<-intersect(paste(c('Random Forest','XGBoost','LightGBM'),'tuned',sep='__'),
                    names(validation_preds))
  if(length(enames)>=2L) w<-rep(1/length(enames),length(enames))
  else {enames<-character();w<-numeric()}
  if(length(enames)>=2L && all(enames %in% names(validation_preds))) {
    ep<-as.numeric(do.call(cbind,validation_preds[enames])%*%w)
    validation_preds[['Ensemble__tuned']]<-ep
    val_score[['Ensemble__tuned']]<-sqrt(mean((ep-y[va])^2))
    unames<-sub('__tuned$','__untuned',enames)
    if(all(unames %in% names(validation_preds))) {
      eu<-rowMeans(do.call(cbind,validation_preds[unames]))
      validation_preds[['Ensemble__untuned']]<-eu
      val_score[['Ensemble__untuned']]<-sqrt(mean((eu-y[va])^2))
    }
  }
  if(is.finite(event_threshold)) for(tag in names(validation_preds)) {
    z <- select_alarm_cutoff(y[va],validation_preds[[tag]],event_threshold)
    bits <- strsplit(tag,'__',fixed=TRUE)[[1]]
    alarm_choices[[paste(key,tag,sep='__')]] <- z$cut
    validation_event_rows[[length(validation_event_rows)+1L]] <- data.frame(
      target=target,horizon=h,model=bits[1],training=bits[2],
      event_threshold=event_threshold,alarm_threshold=z$cut,
      recall_constraint_met=z$feasible,validation_n=length(va),
      validation_TP=z$stats['TP'],validation_FP=z$stats['FP'],
      validation_FN=z$stats['FN'],validation_TN=z$stats['TN'],
      validation_precision=z$stats['precision'],
      validation_recall=z$stats['recall'],validation_F1=z$stats['F1'])
  }
  event_subset <- Filter(function(z) z$target==target && z$horizon==h,
                         validation_event_rows)
  if(length(event_subset)) {
    ev <- do.call(rbind,event_subset)
    ok <- which(is.finite(ev$validation_F1) & ev$recall_constraint_met)
    if(length(ok)) {
      chosen <- ok[order(-ev$validation_F1[ok],-ev$validation_recall[ok])][1]
      ev$event_selected <- seq_len(nrow(ev))==chosen
      validation_event_rows <- c(Filter(function(z) !(z$target==target && z$horizon==h),validation_event_rows),
                                 split(ev,seq_len(nrow(ev))))
    } else {
      ev$event_selected <- rep(FALSE,nrow(ev))
      validation_event_rows <- c(Filter(function(z) !(z$target==target && z$horizon==h),validation_event_rows),
                                 split(ev,seq_len(nrow(ev))))
    }
  }
  if(!exists('validation_rows',inherits=FALSE)) validation_rows<-list()
  for(tag in names(val_score)) {
    bits<-strsplit(tag,'__',fixed=TRUE)[[1]]
    validation_rows[[length(validation_rows)+1L]]<-data.frame(
      target=target,horizon=h,model=bits[1],training=bits[2],
      validation_rmse=as.numeric(val_score[[tag]]),
      persistence_validation_rmse=as.numeric(val_score[['Persistence__baseline']]),
      causal_trend_validation_rmse=if('Causal trend__baseline'%in%names(val_score)) as.numeric(val_score[['Causal trend__baseline']]) else NA_real_,
      strongest_baseline_validation_rmse=min(unlist(val_score[intersect(c('Persistence__baseline','Causal trend__baseline'),names(val_score))])),
      validation_n=length(va))
  }
  valid_candidates<-names(val_score)
  vs<-unlist(val_score[valid_candidates])
  good<-which(is.finite(vs))
  if(length(good)) {
    winner<-valid_candidates[good[which.min(vs[good])]]
    baseline_tags <- intersect(c('Persistence__baseline','Causal trend__baseline'),names(val_score))
    baseline_vals <- unlist(val_score[baseline_tags])
    best_baseline <- baseline_tags[which.min(baseline_vals)]
    if(!winner %in% baseline_tags &&
       as.numeric(val_score[[winner]]) >
         (1-CONFIG$min_selection_gain)*as.numeric(val_score[[best_baseline]]))
      winner<-best_baseline
    bits<-strsplit(winner,'__',fixed=TRUE)[[1]]
    selections[[length(selections)+1L]]<-data.frame(
      target=target,horizon=h,model=bits[1],training=bits[2],
      validation_rmse=as.numeric(val_score[[winner]]),
      persistence_validation_rmse=as.numeric(val_score[['Persistence__baseline']]),
      causal_trend_validation_rmse=if('Causal trend__baseline'%in%names(val_score)) as.numeric(val_score[['Causal trend__baseline']]) else NA_real_,
      best_baseline_model=strsplit(best_baseline,'__',fixed=TRUE)[[1]][1],
      best_baseline_validation_rmse=as.numeric(val_score[[best_baseline]]),
      validation_skill_vs_best_baseline=100*(1-as.numeric(val_score[[winner]])/as.numeric(val_score[[best_baseline]])),
      validation_n=length(va),training_n=length(tr),test_n=length(te),
      train_last_target_time=max(ft[tr]),
      validation_first_origin_time=min(dat$time[va]),
      validation_last_target_time=max(ft[va]),
      test_first_origin_time=min(dat$time[te]))
  }
  if(!exists('shift_rows',inherits=FALSE)) shift_rows<-list()
  for(part in c('train','validation','test')) {
    ids<-switch(part,train=tr,validation=va,test=te)
    shift_rows[[length(shift_rows)+1L]]<-data.frame(
      target=target,horizon=h,partition=part,n=length(ids),
      first_origin_time=min(dat$time[ids]),last_origin_time=max(dat$time[ids]),
      mean_origin=mean(dat[[target]][ids]),sd_origin=sd(dat[[target]][ids]),
      mean_change=mean(y[ids]),sd_change=sd(y[ids]),
      median_abs_change=median(abs(y[ids])),
      persistence_rmse=sqrt(mean(y[ids]^2)),
      positive_change_fraction=mean(y[ids]>0),
      rapid_rise_fraction=if(is.finite(event_threshold)) mean(y[ids]>=event_threshold) else NA_real_)
  }
  baseline_audit[[length(baseline_audit)+1L]] <- data.frame(
    target=target,horizon=h,
    train_persistence_rmse=sqrt(mean(y[tr]^2)),
    validation_persistence_rmse=sqrt(mean(y[va]^2)),
    test_persistence_rmse=sqrt(mean(y[te]^2)),
    train_causal_trend_rmse=sqrt(mean((trend_delta(target,h,tr)-y[tr])^2)),
    validation_causal_trend_rmse=sqrt(mean((trend_delta(target,h,va)-y[va])^2)),
    test_causal_trend_rmse=sqrt(mean((trend_delta(target,h,te)-y[te])^2)),
    train_mean_change=mean(y[tr]),validation_mean_change=mean(y[va]),
    test_mean_change=mean(y[te]),
    validation_test_persistence_ratio=sqrt(mean(y[te]^2))/max(1e-9,sqrt(mean(y[va]^2))),
    validation_test_trend_ratio=sqrt(mean((trend_delta(target,h,te)-y[te])^2))/max(1e-9,sqrt(mean((trend_delta(target,h,va)-y[va])^2))))
  winner_val_pred <- validation_preds[[winner]]
  interval_residuals <- y[va] - winner_val_pred
  interval_q90 <- empirical_residual_radius(interval_residuals, 0.90)
  interval_cal_n <- sum(is.finite(interval_residuals))

  pre<-fit_pre(dat[dev,features,drop=FALSE]);
  full_scaled<-apply_pre(dat[,features,drop=FALSE],pre,scale=TRUE)
  Xdev<-apply_pre(dat[dev,features,drop=FALSE],pre)
  Xtest<-apply_pre(dat[te,features,drop=FALSE],pre)
  test_preds<-list()
  for(name in names(selected)) for(mode in c('untuned','tuned')) {
    result<-tryCatch({
      fit<-model_fit(name,if(name=='LSTM') full_scaled[dev,,drop=FALSE] else Xdev,
        fit_target(name,y,dev,target,h),selected[[name]][[mode]],ids_global=dev,rawX=full_scaled)
      pr<-reconstruct_change(name,model_predict(name,fit,if(name=='LSTM') full_scaled[te,,drop=FALSE] else Xtest,
        ids_global=te,rawX=full_scaled),te,target,h)
      list(fit=fit,pred=pr)
    },error=function(e){logmsg('Final fit warning ',key,' ',name,' ',mode,': ',conditionMessage(e));NULL})
    if(is.null(result)) next
    tag<-paste(name,mode,sep='__');test_preds[[tag]]<-result$pred
    if(mode=='tuned')
      test_preds[[paste(name,'calibrated',sep='__')]]<-calibrate_change(name,result$pred,selected[[name]]$alpha,te,target,h)
    fits[[paste(key,tag,sep='__')]]<-result$fit
    fitmeta[[paste(key,tag,sep='__')]]<-list(pre=pre,features=features,
       Xtest=Xtest,test_ids=te,Xdev=Xdev,dev_ids=dev)
  }
  if(length(enames)>=2L && all(enames %in% names(test_preds))) {
    pp<-do.call(cbind,test_preds[enames]);test_preds[['Ensemble__tuned']]<-as.numeric(pp%*%w)
    u<-sub('__tuned$','__untuned',enames)
    if(all(u%in%names(test_preds))) test_preds[['Ensemble__untuned']]<-rowMeans(do.call(cbind,test_preds[u]))
  }
  test_preds[['Persistence__baseline']]<-rep(0,length(te))
  trend_test <- trend_delta(target,h,te)
  if(all(is.finite(trend_test))) test_preds[['Causal trend__baseline']] <- trend_test
  if(length(good) && !winner %in% names(test_preds))
    stopmsg('Validation winner was not fitted on the held-out partition: ',key,' ',winner)
  for(tag in names(test_preds)) {
    pr<-dat[[target]][te]+test_preds[[tag]]
    bits<-strsplit(tag,'__',fixed=TRUE)[[1]]
    is_selected <- identical(tag, winner)
    q_this <- if(is_selected) interval_q90 else NA_real_
    lo <- if(is.finite(q_this)) pr-q_this else rep(NA_real_,length(pr))
    hi <- if(is.finite(q_this)) pr+q_this else rep(NA_real_,length(pr))
    frame<-data.frame(time=dat$time[te],future_time=ft[te],target=target,
      horizon=h,model=bits[1],training=bits[2],observed=yabs[te],
      predicted=pr,origin_value=dat[[target]][te],
      interval_level=if(is_selected) 0.90 else NA_real_,
      interval_lower=lo,interval_upper=hi,
      interval_calibration_n=if(is_selected) interval_cal_n else NA_integer_,
      interval_calibration_radius=if(is_selected) q_this else NA_real_)
    allpred[[length(allpred)+1L]]<-frame
    if(is_selected) {
      ok_int<-is.finite(frame$interval_lower)&is.finite(frame$interval_upper)&is.finite(frame$observed)
      interval_rows[[length(interval_rows)+1L]]<-data.frame(
        target=target,horizon=h,selected_model=winner,nominal_level=0.90,
        calibration_n=interval_cal_n,calibration_radius=q_this,
        test_n=sum(ok_int),test_coverage=if(any(ok_int)) mean(frame$observed[ok_int]>=frame$interval_lower[ok_int] & frame$observed[ok_int]<=frame$interval_upper[ok_int]) else NA_real_,
        mean_interval_width=if(any(ok_int)) mean(frame$interval_upper[ok_int]-frame$interval_lower[ok_int]) else NA_real_,
        interval_method='validation residual empirical band; not a formal conformal guarantee; test coverage is audit only')
    }
    z<-metrics(frame$observed,frame$predicted)
    allmet[[length(allmet)+1L]]<-data.frame(target=target,horizon=h,
      model=bits[1],training=bits[2],metric=names(z),value=as.numeric(z),n=nrow(frame))
  }
  if(!exists('regime_rows',inherits=FALSE)) regime_rows<-list()
  if(!exists('event_rows',inherits=FALSE)) event_rows<-list()
  for(tag in names(test_preds)) {
    actual_change<-y[te]; forecast_change<-test_preds[[tag]]
    bits<-strsplit(tag,'__',fixed=TRUE)[[1]]
    rising<-is.finite(actual_change) & actual_change>=event_threshold
    for(regime in c('all','rapid_rise','other')) {
      ix<-switch(regime,all=rep(TRUE,length(te)),rapid_rise=rising,other=!rising)
      if(sum(ix)<2L) next
      zz<-metrics(yabs[te][ix],dat[[target]][te][ix]+forecast_change[ix])
      regime_rows[[length(regime_rows)+1L]]<-data.frame(target=target,
        horizon=h,model=bits[1],training=bits[2],regime=regime,
        threshold=event_threshold,n=sum(ix),RMSE=unname(zz['RMSE']),
        MAE=unname(zz['MAE']),Bias=unname(zz['Bias']))
    }
    if(is.finite(event_threshold)) {
      alarm_cut<-alarm_choices[[paste(key,tag,sep='__')]]
      if(is.null(alarm_cut) || !is.finite(alarm_cut)) alarm_cut<-event_threshold
      predicted_rise<-is.finite(forecast_change) & forecast_change>=alarm_cut
      tp<-sum(predicted_rise & rising); fp<-sum(predicted_rise & !rising)
      fn<-sum(!predicted_rise & rising); tn<-sum(!predicted_rise & !rising)
      event_rows[[length(event_rows)+1L]]<-data.frame(target=target,horizon=h,
        model=bits[1],training=bits[2],threshold=event_threshold,
        alarm_threshold=alarm_cut,
        TP=tp,FP=fp,FN=fn,TN=tn,
        precision=if(tp+fp>0) tp/(tp+fp) else NA_real_,
        recall=if(tp+fn>0) tp/(tp+fn) else NA_real_,
        F1=if(2*tp+fp+fn>0) 2*tp/(2*tp+fp+fn) else NA_real_)
    }
  }
  logmsg('Completed ',key,' with ',length(test_preds),' prediction series.')
}
if(!length(allpred)) stopmsg('No valid model predictions. See pipeline_log.txt.')
PRED<-do.call(rbind,allpred);MET<-do.call(rbind,allmet)
if(length(interval_rows)) writecsv(do.call(rbind,interval_rows),'predictive_uncertainty_interval_summary.csv')
SELECTION<-if(length(selections)) do.call(rbind,selections) else data.frame(target=character(),horizon=numeric(),model=character(),training=character(),validation_rmse=numeric())
if(length(event_fold_rows)) writecsv(do.call(rbind,event_fold_rows),'event_aware_rolling_origin_folds.csv')
if(length(classifier_fold_rows)) writecsv(do.call(rbind,classifier_fold_rows),'event_classifier_rolling_origin_ml_cv.csv')
if(length(rolling_baseline_rows)) writecsv(do.call(rbind,rolling_baseline_rows),'rolling_origin_baseline_cv.csv')
if(length(classifier_cv_rows)) writecsv(do.call(rbind,classifier_cv_rows),'event_classifier_training_oof_cv.csv')
if(length(classifier_validation_rows)) writecsv(do.call(rbind,classifier_validation_rows),'event_classifier_validation_gate.csv')
if(length(classifier_test_rows)) writecsv(do.call(rbind,classifier_test_rows),'event_classifier_heldout_test.csv')
if(length(classifier_status_rows)) writecsv(do.call(rbind,classifier_status_rows),'event_classifier_qualification_status.csv')
if(length(classifier_test_predictions)) writecsv(do.call(rbind,classifier_test_predictions),'event_classifier_heldout_predictions.csv')
if(exists('episode_summary_rows') && length(episode_summary_rows))
  writecsv(do.call(rbind,episode_summary_rows),'heldout_distinct_episode_detection.csv')
if(exists('episode_detail_rows') && length(episode_detail_rows))
  writecsv(do.call(rbind,episode_detail_rows),'heldout_episode_alarm_matches.csv')
writecsv(SELECTION,'validation_selected_models.csv')
if(exists('validation_rows') && length(validation_rows))
  writecsv(do.call(rbind,validation_rows),'validation_candidate_leaderboard.csv')
if(exists('shift_rows') && length(shift_rows))
  writecsv(do.call(rbind,shift_rows),'train_validation_test_distribution_audit.csv')
if(length(calibration_audit)) writecsv(do.call(rbind,calibration_audit),'cv_shrinkage_calibration.csv')
if(length(validation_event_rows)) writecsv(do.call(rbind,validation_event_rows),'legacy_regression_threshold_validation.csv')
if(length(baseline_audit)) writecsv(do.call(rbind,baseline_audit),'validation_test_baseline_shift_audit.csv')
TUNE<-if(length(tuneaudit)) do.call(rbind,tuneaudit) else data.frame()
writecsv(PRED,'test_predictions.csv');writecsv(MET,'test_metrics_long.csv')
writecsv(TUNE,'cv_hyperparameter_audit.csv')
if(exists('regime_rows') && length(regime_rows))
  writecsv(unique(do.call(rbind,regime_rows)),'heldout_regime_metrics.csv')
if(exists('event_rows') && length(event_rows))
  writecsv(unique(do.call(rbind,event_rows)),'heldout_escalation_screening.csv')
persist<-MET[MET$model=='Persistence' & MET$metric=='RMSE',
             c('target','horizon','value')]
names(persist)[3]<-'persistence_rmse'
compare<-merge(MET[MET$metric=='RMSE',c('target','horizon','model','training','value')],
               persist,by=c('target','horizon'))
compare$skill_percent<-100*(1-compare$value/compare$persistence_rmse)
writecsv(compare,'heldout_skill_vs_persistence.csv')
selected_test<-merge(SELECTION,compare,by=c('target','horizon','model','training'),all.x=TRUE)
names(selected_test)[names(selected_test)=='value']<-'test_rmse'
selected_test$validation_test_rmse_ratio <- selected_test$test_rmse/pmax(selected_test$validation_rmse,1e-9)
selected_test$generalization_warning <- is.finite(selected_test$validation_test_rmse_ratio) & selected_test$validation_test_rmse_ratio >= CONFIG$drift_warn_ratio
selected_test$beats_persistence <- is.finite(selected_test$test_rmse) &
  is.finite(selected_test$persistence_rmse) &
  selected_test$test_rmse < selected_test$persistence_rmse
trend_rmse <- MET[MET$model=='Causal trend' & MET$metric=='RMSE',c('target','horizon','value')]
names(trend_rmse)[3]<-'test_causal_trend_rmse'
selected_test<-merge(selected_test,trend_rmse,by=c('target','horizon'),all.x=TRUE)
selected_test$best_test_baseline_rmse<-pmin(selected_test$persistence_rmse,selected_test$test_causal_trend_rmse,na.rm=TRUE)
selected_test$test_skill_vs_best_baseline_percent<-100*(1-selected_test$test_rmse/selected_test$best_test_baseline_rmse)
writecsv(selected_test,'validation_selected_heldout_performance.csv')
assessment <- selected_test[,intersect(c('target','horizon','model','training',
  'validation_rmse','test_rmse','best_test_baseline_rmse',
  'test_skill_vs_best_baseline_percent','validation_test_rmse_ratio',
  'generalization_warning','beats_persistence'),names(selected_test)),drop=FALSE]
if(length(interval_rows)) {
  iu<-do.call(rbind,interval_rows)
  assessment<-merge(assessment,iu[,c('target','horizon','nominal_level',
    'calibration_n','calibration_radius','test_coverage','mean_interval_width')],
    by=c('target','horizon'),all.x=TRUE)
}
if(length(classifier_status_rows)) {
  cs<-do.call(rbind,classifier_status_rows)
  assessment<-merge(assessment,cs[,intersect(c('target','horizon','status','reason',
    'train_events','validation_events','test_events'),names(cs))],
    by=c('target','horizon'),all.x=TRUE)
}
if(!'status' %in% names(assessment)) assessment$status <- NA_character_
assessment$interpretation <- ifelse(!is.na(assessment$status) & assessment$status!='PASSED_EPISODE_VALIDATION_GATE_TEST_AUDIT_ONLY',
  'Forecasting result only; rapid-rise detector not qualified',
  ifelse(!is.na(assessment$generalization_warning) & assessment$generalization_warning,
    'Generalization warning; uncertainty band is descriptive only',
    'Interpret alongside baseline skill, regime metrics, and interval coverage'))
writecsv(assessment,'predictive_thermal_safety_assessment_summary.csv')
if(any(selected_test$generalization_warning,na.rm=TRUE))
  logmsg('GENERALIZATION WARNING: selected validation-to-test RMSE ratio exceeds ',CONFIG$drift_warn_ratio,'. See validation_selected_heldout_performance.csv')
regime_keys <- c('target','horizon','model','training')
if(!exists('regime_rows') || !length(regime_rows)) stopmsg('No regime metrics available')
reg <- unique(do.call(rbind,regime_rows))
selkeys <- SELECTION[,regime_keys,drop=FALSE]
if(anyDuplicated(selkeys[,c('target','horizon')]))
  stopmsg('Multiple selected configurations for a target/horizon')
if(anyDuplicated(reg[,c(regime_keys,'regime')]))
  stopmsg('Duplicate configuration-specific regime metrics')
selreg <- merge(selkeys,reg,by=regime_keys,all.x=TRUE)
if(anyNA(selreg$regime)) stopmsg('Selected configuration lacks regime metrics')
for(i in seq_len(nrow(selreg))) {
  r <- selreg[i,]
  z <- PRED[PRED$target==r$target & PRED$horizon==r$horizon &
            PRED$model==r$model & PRED$training==r$training,,drop=FALSE]
  rising <- (z$observed-z$origin_value)>=r$threshold
  ix <- switch(as.character(r$regime),all=rep(TRUE,nrow(z)),
               rapid_rise=rising,other=!rising)
  ix <- ix & is.finite(z$observed) & is.finite(z$predicted)
  actual <- sqrt(mean((z$predicted[ix]-z$observed[ix])^2))
  if(sum(ix)!=r$n || !isTRUE(all.equal(actual,r$RMSE,tolerance=1e-8)))
    stopmsg('Selected regime RMSE audit failed: ',r$target,' ',r$horizon,' ',r$regime)
}
writecsv(selreg,'validation_selected_regime_metrics.csv')
if(exists('event_rows') && length(event_rows)) {
  evt<-do.call(rbind,event_rows)
  selevent<-merge(SELECTION[,c('target','horizon','model','training')],evt,
                  by=c('target','horizon','model','training'),all.x=TRUE)
  writecsv(selevent,'validation_selected_escalation_screening.csv')
  if(length(validation_event_rows)) {
    evsel<-do.call(rbind,validation_event_rows)
    evsel<-evsel[!is.na(evsel$event_selected) & evsel$event_selected,,drop=FALSE]
    evtest<-merge(evsel,evt,by=c('target','horizon','model','training'),all.x=TRUE)
    writecsv(evtest,'legacy_regression_threshold_screening.csv')
  }
}
wide <- reshape(MET[MET$metric=='RMSE',c('target','horizon','model','training','value')],
                idvar=c('target','horizon','model'),timevar='training',direction='wide')
if(all(c('value.untuned','value.tuned') %in% names(wide))) {
  wide$delta_rmse <- wide$value.tuned-wide$value.untuned
  writecsv(wide,'heldout_tuning_comparison.csv')
}
for(hh in CONFIG$horizons) {
  ff <- dat[[paste0('future_time_',hh)]]
  usable_dev <- which(seq_len(n)<=b & is.finite(ff) & ff<dat$time[b+1L])
  stopifnot(all(ff[usable_dev] < dat$time[b+1L]))
}


FIGURE_FILES <- c(
 'Temperature_All_Model_Forecasts.png',
 'Pressure_All_Model_Forecasts.png',
 'Heldout_Model_Error_Comparison.png',
 'SHAP_Global_and_Beeswarm.png',
 'SHAP_Dependence_and_LIME.png',
 'Independent_Uncertainty_and_Block_Bootstrap.png',
 'ML_Incremental_Value_vs_Baselines.png',
 'Temporal_Distribution_Shift_and_Generalization.png',
 'Heating_Cooling_Transition_and_Safety_Scope.png',
 'Forecast_Horizon_Thermal_Safety_Assessment.png'
)
A4_FIG_WIDTH_IN <- 7.48
A4_FIG_HEIGHT_IN <- 10.10
A4_DPI <- 600L

theme_set(theme_bw(base_size=9))
short_label <- function(x, width=18L) {
  vapply(as.character(x),function(z) paste(strwrap(z,width=width),collapse='\n'),character(1))
}

plot_style <- function(p) p + theme(
  text=element_text(family='sans',colour='black'),
  plot.title=element_text(size=9.0,face='bold',lineheight=1.02,
                          margin=margin(b=5)),
  plot.subtitle=element_text(size=7,lineheight=1.04,margin=margin(b=4)),
  axis.title=element_text(size=8.3,face='bold'),
  axis.text=element_text(size=7.5,colour='black'),
  strip.text=element_text(size=8.5,face='bold'),
  legend.title=element_text(size=7.3,face='bold'),
  legend.text=element_text(size=7,margin=margin(l=0,r=1)),
  legend.position='bottom',
  legend.direction='horizontal',
  legend.box='vertical',
  legend.spacing.x=grid::unit(2,'mm'),
  legend.spacing.y=grid::unit(1,'mm'),
  legend.key.width=grid::unit(5,'mm'),
  legend.key.height=grid::unit(3,'mm'),
  legend.box.spacing=grid::unit(1,'mm'),
  plot.margin=margin(10,10,11,10),
  panel.grid.minor=element_blank())

portable_png_export <- function(plot, path, width, height, dpi) {
  attempts <- list()
  if (requireNamespace('ragg', quietly=TRUE)) {
    attempts[['ragg']] <- function() ragg::agg_png(
      filename=path,width=width,height=height,units='in',res=dpi,
      background='white')
  }
  if (identical(.Platform$OS.type,'windows')) {
    attempts[['windows']] <- function() grDevices::png(
      filename=path,width=width,height=height,units='in',res=dpi,
      type='windows',bg='white')
  }
  if (identical(Sys.info()[['sysname']],'Darwin')) {
    attempts[['quartz']] <- function() grDevices::png(
      filename=path,width=width,height=height,units='in',res=dpi,
      type='quartz',bg='white')
  }
  attempts[['default']] <- function() grDevices::png(
    filename=path,width=width,height=height,units='in',res=dpi,bg='white')
  if (isTRUE(capabilities('cairo'))) {
    attempts[['cairo']] <- function() grDevices::png(
      filename=path,width=width,height=height,units='in',res=dpi,
      type='cairo',bg='white')
  }
  errors <- character()
  for (method in names(attempts)) {
    if (file.exists(path)) unlink(path)
    previous_device <- grDevices::dev.cur()
    ok <- tryCatch({
      attempts[[method]]()
      print(plot)
      grDevices::dev.off()
      TRUE
    }, error=function(e) {
      errors <<- c(errors,paste0(method,': ',conditionMessage(e)))
      FALSE
    })
    if (!ok && grDevices::dev.cur()!=previous_device) {
      try(grDevices::dev.off(),silent=TRUE)
    }
    bytes <- if (file.exists(path)) file.info(path)$size else NA_real_
    if (ok && is.finite(bytes) && bytes>10000) {
      logmsg('PNG device: ',method,'; bytes: ',bytes)
      return(invisible(method))
    }
    if (ok) errors <- c(errors,paste0(method,': PNG missing or too small'))
  }
  stopmsg('PNG rendering failed. Tried: ',paste(errors,collapse=' | '),
          '. On macOS try restarting RStudio and using Quartz; optionally install.packages("ragg").')
}

compose4 <- function(panels,file,title) {
  if(length(panels)!=4L || any(vapply(panels,is.null,logical(1))))
    stopmsg('Figure ',file,' must contain exactly four populated panels.')
  panel_letters <- letters[1:4]
  panels <- lapply(seq_along(panels),function(i) {
    p <- panels[[i]]
    old_title <- p$labels$title
    if(is.null(old_title) || !length(old_title) || is.na(old_title)) old_title <- 'Panel'
    old_title <- paste(old_title,collapse=' ')
    p + ggplot2::labs(title=paste0('(',panel_letters[i],') ',
                      paste(strwrap(old_title,width=29),collapse='\n'))) +
      ggplot2::theme(plot.title=ggplot2::element_text(size=8.7,hjust=0,
                            margin=ggplot2::margin(b=5),lineheight=1.05),
                     legend.text=ggplot2::element_text(size=7),
                     legend.title=ggplot2::element_text(size=7.3))
  })
  if (identical(file,'Heating_Cooling_Transition_and_Safety_Scope.png')) {
    panels[[2L]] <- panels[[2L]] + ggplot2::theme(
      axis.title.y=ggplot2::element_text(margin=ggplot2::margin(r=3)),
      axis.text.y=ggplot2::element_text(margin=ggplot2::margin(r=2)))
  }
  for(i in seq_along(panels)) {
    b <- tryCatch(ggplot2::ggplot_build(panels[[i]]),
                  error=function(e) stopmsg('Panel ',i,' in ',file,': ',conditionMessage(e)))
    if(!length(b$data) || !any(vapply(b$data,function(d) nrow(d)>0,logical(1))))
      stopmsg('Panel ',i,' has no plotted observations: ',file)
  }
  independent_axes <- file %in% c('ML_Incremental_Value_vs_Baselines.png',
                                  'Forecast_Horizon_Thermal_Safety_Assessment.png',
                                  'Heating_Cooling_Transition_and_Safety_Scope.png')
  layout_panels <- if(independent_axes) lapply(panels,function(p)
    patchwork::wrap_elements(full=ggplot2::ggplotGrob(p),clip=FALSE)) else panels
  row_heights <- if(identical(file,'ML_Incremental_Value_vs_Baselines.png'))
    c(0.85,1.35) else c(1,1)
  full <- patchwork::wrap_plots(layout_panels,ncol=2,nrow=2,
                                  widths=c(1,1),heights=row_heights) +
    patchwork::plot_annotation(
      title=paste(strwrap(title,width=65),collapse='\n'),
      subtitle='Laboratory ARC data | Chronological evaluation',
      caption=if(identical(file,'Heldout_Model_Error_Comparison.png'))
        paste('Model IDs: 1 = Random Forest; 2 = XGBoost; 3 = LightGBM;',
              '4 = LSTM; 5 = Trend residual XGBoost; 6 = Ensemble',sep='\n') else NULL,
      theme=theme(plot.title=element_text(size=11,face='bold',lineheight=1.05,
                                          margin=margin(b=5)),
                  plot.subtitle=element_text(size=8,margin=margin(b=8)),
                  plot.caption=element_text(size=9,colour='black',hjust=0,
                                            lineheight=1.15,margin=margin(t=8)),
                  plot.margin=margin(12,13,14,13)))
  png_path <- file.path(OUT,file)
  tmp_png <- tempfile(pattern='figure_',tmpdir=OUT,fileext='.png')
  on.exit(unlink(tmp_png),add=TRUE)
  portable_png_export(plot=full,path=tmp_png,
                      width=A4_FIG_WIDTH_IN,height=A4_FIG_HEIGHT_IN,
                      dpi=A4_DPI)
  if(!file.exists(tmp_png) || !is.finite(file.info(tmp_png)$size) ||
     file.info(tmp_png)$size<10000)
    stopmsg('PNG export failed for ',file)
  if(!file.copy(tmp_png,png_path,overwrite=TRUE))
    stopmsg('Cannot save ',png_path)
  logmsg('Saved ',basename(png_path),' (',file.info(png_path)$size,
         ' bytes; A4-ready 600 dpi)')
}
get_selected <- function(target,h) {
 x <- SELECTION[SELECTION$target==target &
                SELECTION$horizon==h & is.finite(SELECTION$validation_rmse),,drop=FALSE]
 if(!nrow(x)) stopmsg('No validation-selected model for ',target,' at ',h,' min.')
 model <- x$model[which.min(x$validation_rmse)]
 mode <- x$training[which.min(x$validation_rmse)]
 z <- PRED[PRED$target==target & PRED$horizon==h &
            PRED$model==model & PRED$training==mode,,drop=FALSE]
 z <- z[is.finite(z$observed)&is.finite(z$predicted)&is.finite(z$future_time),,drop=FALSE]
 if(nrow(z)<5) stopmsg('No valid selected predictions for ',target,' ',h)
 z <- z[order(z$future_time),,drop=FALSE]
 list(z=z,model=paste(model,mode,sep=" / "))
}
target_unit <- function(target) if(target=='temp') 'Temperature (°C)' else 'Pressure (bar)'
thin <- function(z,maxn=1200L) {
 if(nrow(z)<=maxn) return(z)
 z[unique(as.integer(round(seq(1,nrow(z),length.out=maxn)))),,drop=FALSE]
}
selected_trace <- function(target,h) {
 v <- get_selected(target,h); z <- thin(v$z,CONFIG$max_plot_points)
 q <- rbind(data.frame(time=z$future_time,value=z$observed,series='Measured'),
            data.frame(time=z$future_time,value=z$predicted,series='Forecast'))
 p <- ggplot(q,aes(time,value,color=series))+
   geom_line(linewidth=.85)+
   scale_color_manual(values=c(Measured='#222222',Forecast='#D55E00'))+
   labs(title=paste(toupper(target),'|',h,'min ahead'),
        subtitle=paste('Validation-selected:',v$model),
        x='Future measurement time (min)',y=target_unit(target),color=NULL)
 plot_style(p)
}

history_panel <- function(target) {
 z <- thin(dat[,c('time',target),drop=FALSE],CONFIG$max_plot_points)
 names(z)[2] <- 'value'
 plot_style(ggplot(z,aes(time,value))+geom_line(color='#2878B5',linewidth=.85)+
  labs(title=paste(toupper(target),'| observed ARC history'),
       x='Experiment time (min)',y=target_unit(target)))
}

model_order <- c('Random Forest','XGBoost','LightGBM','LSTM','Trend residual XGBoost','Ensemble')
model_palette <- c('Random Forest'='#1877A2','XGBoost'='#D55E00',
                   'LightGBM'='#009E73','LSTM'='#8E55B7',
                   'Trend residual XGBoost'='#795548','Ensemble'='#B68B15')
model_forecast <- function(target,h) {
 z <- PRED[PRED$target==target & PRED$horizon==h &
           PRED$model %in% model_order &
           PRED$training %in% c('untuned','tuned') &
           is.finite(PRED$predicted),,drop=FALSE]
 if(nrow(z)<10L) stopmsg('No model forecasts for ',target,' ',h)
 z$model <- factor(z$model,levels=model_order)
 z$training <- factor(z$training,levels=c('untuned','tuned'),
                       labels=c('Baseline configuration','Hyperparameter-tuned'))
 ts <- sort(unique(z$future_time))
 if(length(ts)>450L) ts <- ts[unique(as.integer(round(seq(1,length(ts),length.out=450L))))]
 z <- z[z$future_time %in% ts,,drop=FALSE]
 actual <- unique(z[,c('future_time','observed'),drop=FALSE])
 p <- ggplot(z,aes(future_time,predicted,color=model,group=model))+
   geom_line(linewidth=.55,alpha=.85)+
   geom_line(data=actual,aes(x=future_time,y=observed),
             inherit.aes=FALSE,color='black',linewidth=.9)+
   facet_wrap(~training,ncol=1)+
   scale_color_manual(values=model_palette,drop=TRUE,na.translate=FALSE,
                      labels=function(z) short_label(z,18L))+
   guides(color=guide_legend(ncol=2,byrow=TRUE,override.aes=list(linewidth=1.1)))+
   labs(title=paste(toupper(target),'|',h,'min | all models'),
        subtitle='Black: measured | Color: predicted',
        x='Future measurement time (min)',y=target_unit(target),color='Model')
 plot_style(p)+theme(legend.text=element_text(size=6.4),
                     strip.text=element_text(size=7),
                     legend.key.height=grid::unit(2.6,'mm'))
}
residual_distribution <- function(target) {
 z <- PRED[PRED$target==target & PRED$model %in% model_order &
           PRED$training=='tuned' & is.finite(PRED$predicted) &
           is.finite(PRED$observed),,drop=FALSE]
 if(nrow(z)<10L) stopmsg('No tuned residuals for ',target)
 z$error <- z$predicted-z$observed
 z$horizon <- factor(z$horizon,levels=c(5,15,30),
                     labels=c('5 min','15 min','30 min'))
 plot_style(ggplot(z,aes(horizon,error,fill=horizon))+
  geom_boxplot(outlier.alpha=.12,show.legend=FALSE)+
  geom_hline(yintercept=0,linetype=2)+
  labs(title=paste(toupper(target),'| tuned-model residual distributions'),
       x='Forecast horizon',y='Predicted minus observed'))
}
compose4(list(model_forecast('temp',5),model_forecast('temp',15),
              model_forecast('temp',30),residual_distribution('temp')),
         FIGURE_FILES[1],'Temperature: all model forecasts and residual distribution')
compose4(list(model_forecast('pressure',5),model_forecast('pressure',15),
              model_forecast('pressure',30),residual_distribution('pressure')),
         FIGURE_FILES[2],'Pressure: all model forecasts and residual distribution')

TUNE$horizon <- as.numeric(TUNE$horizon)
TUNE$cv_rmse <- as.numeric(TUNE$cv_rmse)
tuning_panel <- function(target) {
  z <- TUNE[TUNE$target==target & is.finite(TUNE$cv_rmse),,drop=FALSE]
  if(nrow(z)<2L) stopmsg('Insufficient CV results for ',target)
  z$candidate <- ave(seq_len(nrow(z)),paste(z$horizon,z$model),FUN=seq_along)
  z$horizon <- factor(z$horizon,levels=CONFIG$horizons,
                      labels=paste(CONFIG$horizons,'min'))
  plot_style(ggplot(z,aes(candidate,cv_rmse,color=horizon,group=horizon))+
    geom_point(size=2.8)+geom_line(linewidth=.9)+
    facet_wrap(~model,scales='free_y',ncol=2)+
    scale_x_continuous(breaks=seq(1,max(z$candidate),by=2))+
    labs(title=paste(toupper(target),'| training-only CV search'),
         x='Hyperparameter candidate index',y='Expanding-window CV RMSE',
         color='Horizon'))
}

tuning_gain <- function() {
 z <- TUNE[is.finite(TUNE$cv_rmse),,drop=FALSE]
 if(nrow(z)<2) stopmsg('No CV tuning improvement data')
 z$key <- paste(z$target,z$horizon,z$model,sep='__')
 pairs <- split(z,z$key)
 parts <- lapply(pairs,function(x) {
   if(nrow(x)<2L) return(NULL)
   data.frame(model=x$model[1],target=x$target[1],horizon=x$horizon[1],
              gain=x$cv_rmse[1]-min(x$cv_rmse))
 })
 parts <- Filter(Negate(is.null),parts)
 if(!length(parts)) stopmsg('No comparable CV parameter candidates.')
 w <- do.call(rbind,parts)
 plot_style(ggplot(w,aes(factor(horizon),gain,fill=model))+
  geom_col(position='dodge')+facet_wrap(~target,scales='free_y')+
  labs(title='CV improvement from hyperparameter selection',
       x='Forecast horizon (min)',y='Baseline CV RMSE − best CV RMSE',
       fill='Model'))
}
validation_winners <- function() {
 z <- SELECTION[is.finite(SELECTION$validation_rmse),,drop=FALSE]
 if(!nrow(z)) stopmsg('No validation-selected models')
 z$label <- paste(z$target,z$horizon,'min')
 plot_style(ggplot(z,aes(label,validation_rmse,fill=model))+
  geom_col()+coord_flip()+
  labs(title='Validation-selected model for each task',
       x='Target / forecast horizon',y='Validation RMSE',fill='Model'))
}

error_metric_panel <- function(metric) {
 z <- MET[MET$metric==metric & MET$model %in% model_order &
          MET$training %in% c('untuned','tuned') &
          is.finite(MET$value),,drop=FALSE]
 if(!nrow(z)) stopmsg('Missing metric ',metric)
 z$model <- factor(z$model,levels=model_order)
 z$training <- factor(z$training,levels=c('untuned','tuned'),
                      labels=c('Baseline configuration','Hyperparameter-tuned'))
 z$horizon <- factor(z$horizon,levels=c(5,15,30),
                     labels=c('5 min','15 min','30 min'))
 plot_style(ggplot(z,aes(model,value,fill=training))+
  geom_col(position=position_dodge2(width=.8,preserve='single'),width=.75)+
  facet_grid(target~horizon,scales='free_y')+
  scale_x_discrete(labels=function(x) as.character(match(x,model_order)),
                   expand=ggplot2::expansion(add=0.55))+
  scale_fill_manual(values=c('Baseline configuration'='#899EB0',
                             'Hyperparameter-tuned'='#1979B8'))+
  labs(title=switch(metric,
         RMSE='Root mean squared error',
         MAE='Mean absolute error',
         R2='Coefficient of determination (R-squared)',
         MAPE='Mean absolute percentage error',
         paste('Held-out',metric)),
       x='Model ID',
       y=if(metric=='R2') expression(R^2)
         else if(metric=='MAPE') 'MAPE (%)' else metric,
       fill='Model fit')+
  theme(axis.text.x=element_text(angle=0,hjust=0.5,vjust=1,size=7.5,
                                 face='plain',margin=margin(t=4)),
        axis.title.x=element_text(size=8,margin=margin(t=5)),
        panel.spacing.x=grid::unit(2.2,'mm'),
        axis.ticks.length.x=grid::unit(1.2,'mm'),
        legend.position='bottom',
        legend.text=element_text(size=7.5,face='plain'),
        legend.title=element_text(size=7.3,face='bold'),
        legend.key.width=grid::unit(5,'mm'),
        legend.spacing.x=grid::unit(2,'mm'),
        legend.box.margin=margin(t=3,b=4),
        legend.box='horizontal',
        legend.direction='horizontal')+
  guides(fill=guide_legend(ncol=1,byrow=TRUE)))
}
compose4(lapply(c('RMSE','MAE','R2','MAPE'),error_metric_panel),
         FIGURE_FILES[3],'Held-out forecasting error: model comparison')

reference_h <- CONFIG$explain_horizon
explain_xgb <- function(target,h) {
 tag <- paste(paste(target,h,sep='_'),'XGBoost__tuned',sep='__')
 fit <- fits[[tag]]; meta <- fitmeta[[tag]]
 if(is.null(fit)||is.null(meta))
   stopmsg('Tuned XGBoost is required for Figure 7/8: ',tag)
 ids <- unique(as.integer(round(seq(1,nrow(meta$Xtest),
                             length.out=min(500L,nrow(meta$Xtest))))))
 X <- as.matrix(meta$Xtest[ids,,drop=FALSE])
 S <- as.matrix(predict(fit,xgboost::xgb.DMatrix(X),predcontrib=TRUE))
 if(ncol(S)!=ncol(X)+1L) stopmsg('Unexpected SHAP matrix width: ',tag)
 S <- S[,seq_len(ncol(X)),drop=FALSE]
 colnames(S) <- colnames(X)
 if(!all(is.finite(S))) stopmsg('Nonfinite SHAP values: ',tag)
 list(X=X,S=S,fit=fit,meta=meta)
}
beeswarm_data <- function(ex,top,n_bins=55L) {
 parts <- vector('list',length(top))
 for(j in seq_along(top)) {
   f <- top[j]; v <- as.numeric(ex$X[,f]); s <- as.numeric(ex$S[,f])
   rank_value <- if(length(unique(v))>1) rank(v,ties.method='average')/length(v)
                 else rep(.5,length(v))
   lo <- min(s); hi <- max(s)
   bins <- if(hi>lo) pmin(n_bins,1L+floor((s-lo)/(hi-lo+1e-12)*n_bins))
           else rep(1L,length(s))
   offsets <- numeric(length(s))
   for(bb in unique(bins)) {
     ids <- which(bins==bb); k <- seq_along(ids)-1L
     shift <- ifelse(k%%2L==0L,1,-1)*ceiling(k/2L)
     mx <- max(abs(shift))
     offsets[ids] <- if(mx>0) shift/mx*.34 else 0
   }
   parts[[j]] <- data.frame(feature=f,shap=s,rank_value=rank_value,
                            y=length(top)-j+1L+offsets)
 }
 do.call(rbind,parts)
}
local_surrogate <- function(ex,ix,n_background=150L) {
 X <- ex$X
 anchor <- as.numeric(X[ix,,drop=FALSE])
 pool <- as.matrix(ex$meta$Xdev)
 if(nrow(pool)<5) stopmsg('Insufficient development background')
 ids <- unique(as.integer(round(seq(1,nrow(pool),
                             length.out=min(n_background,nrow(pool))))))
 bg <- pool[ids,,drop=FALSE]
 alpha <- seq(.05,.95,length.out=nrow(bg))
 synthetic <- sweep(bg,2,anchor,'-')
 synthetic <- sweep(synthetic,1,1-alpha,'*')
 synthetic <- sweep(synthetic,2,anchor,'+')
 Z <- rbind(anchor,synthetic)
 colnames(Z) <- colnames(X)
 sdv <- apply(pool,2,sd)
 sdv[!is.finite(sdv)|sdv<1e-8] <- 1
 zz <- sweep(sweep(Z,2,anchor,'-'),2,sdv,'/')
 d <- sqrt(rowMeans(zz^2))
 pos <- d[is.finite(d)&d>0]
 bw <- if(length(pos)) max(median(pos),.05) else 1
 w <- pmax(exp(-(d/bw)^2),1e-6)
 yy <- as.numeric(predict(ex$fit,xgboost::xgb.DMatrix(Z)))
 design <- cbind(Intercept=1,zz)
 penalty <- diag(c(0,rep(.1,ncol(zz))))
 beta <- tryCatch(as.numeric(solve(crossprod(design,w*design)+penalty,
                                   crossprod(design,w*yy))),
                  error=function(e) stopmsg('Local surrogate ridge solve: ',conditionMessage(e)))
 names(beta) <- colnames(design)
 yh <- as.numeric(design%*%beta)
 den <- sum(w*(yy-weighted.mean(yy,w))^2)
 fidelity <- if(den>1e-12) 1-sum(w*(yy-yh)^2)/den else NA_real_
 list(coefficient=beta[-1],fidelity=fidelity)
}
shap_global <- function(ex,target) {
 imp <- sort(colMeans(abs(ex$S)),decreasing=TRUE)
 top <- names(head(imp,10L))
 df <- data.frame(feature=factor(top,levels=rev(top)),importance=as.numeric(imp[top]))
 plot_style(ggplot(df,aes(feature,importance))+
  geom_col(fill='#2878B5')+coord_flip()+
  scale_x_discrete(labels=function(z) short_label(z,20L))+
  labs(title=paste(toupper(target),'| global TreeSHAP'),
       x=NULL,y='Mean absolute SHAP contribution'))
}
shap_beeswarm <- function(ex,target) {
 imp <- sort(colMeans(abs(ex$S)),decreasing=TRUE)
 top <- names(head(imp,10L))
 df <- beeswarm_data(ex,top)
 plot_style(ggplot(df,aes(shap,y,color=rank_value))+
  geom_vline(xintercept=0,linetype=2,color='grey50')+
  geom_point(size=.8,alpha=.65)+
  scale_y_continuous(breaks=seq_along(top),labels=short_label(rev(top),20L),
                     expand=expansion(add=.7))+
  scale_color_gradient(low='#2676BE',high='#D93A31',limits=c(0,1),
                       breaks=c(0,0.25,0.50,0.75,1),
                       labels=c('0.00','0.25','0.50','0.75','1.00'),
                       name='Feature value rank',
                       guide=guide_colorbar(direction='horizontal',
                         barwidth=grid::unit(47,'mm'),
                         barheight=grid::unit(3.5,'mm'),ticks=TRUE,
                         label.position='bottom',title.position='top'))+
  labs(title=paste(toupper(target),'| SHAP beeswarm'),
       x='SHAP contribution',y=NULL)+
  theme(legend.position='bottom',
        legend.direction='horizontal',
        legend.text.position='bottom',
        legend.justification='center',
        legend.text=element_text(size=6.8,margin=margin(t=1,l=1,r=1)),
        legend.title=element_text(size=7,margin=margin(b=2)),
        legend.spacing.x=grid::unit(2,'mm'),
        legend.key.width=grid::unit(5,'mm'),
        legend.box.margin=margin(t=3,b=4),
        plot.margin=margin(9,9,12,9)))
}

shap_dependence <- function(ex,target) {
 imp <- sort(colMeans(abs(ex$S)),decreasing=TRUE)
 f <- names(imp)[1L]
 z <- data.frame(value=as.numeric(ex$X[,f]),shap=as.numeric(ex$S[,f]))
 plot_style(ggplot(z,aes(value,shap))+
  geom_point(color='#2878B5',alpha=.6,size=1.7)+
  geom_hline(yintercept=0,linetype=2)+
  labs(title=paste(toupper(target),'| SHAP dependence: ',f),
       x=f,y='SHAP contribution'))
}
lime_panel <- function(ex,target) {
 ix <- as.integer(ceiling(nrow(ex$X)/2))
 loc <- local_surrogate(ex,ix,CONFIG$explanation_background)
 co <- loc$coefficient
 co <- co[is.finite(co)]
 if(!length(co)) stopmsg('Local surrogate coefficients missing for ',target)
 keep <- names(head(sort(abs(co),decreasing=TRUE),10L))
 z <- data.frame(feature=factor(keep,levels=rev(keep)),
                 effect=as.numeric(co[keep]))
 subtitle <- if(is.finite(loc$fidelity))
   sprintf('Local surrogate weighted R² = %.2f',loc$fidelity)
   else 'Local surrogate fidelity undefined'
 plot_style(ggplot(z,aes(feature,effect,fill=effect>0))+
  geom_col(show.legend=FALSE)+coord_flip()+
  scale_fill_manual(values=c('TRUE'='#D95F42','FALSE'='#2878B5'))+
  labs(title=paste(toupper(target),'| LIME-style explanation'),
       subtitle=subtitle,x=NULL,y='Local effect per training SD'))
}
ext <- lapply(c('temp','pressure'),function(target) explain_xgb(target,reference_h))
names(ext) <- c('temp','pressure')
compose4(list(shap_global(ext$temp,'temp'),shap_beeswarm(ext$temp,'temp'),
              shap_global(ext$pressure,'pressure'),shap_beeswarm(ext$pressure,'pressure')),
         FIGURE_FILES[4],'Global TreeSHAP importance and SHAP beeswarm')
compose4(list(shap_dependence(ext$temp,'temp'),lime_panel(ext$temp,'temp'),
              shap_dependence(ext$pressure,'pressure'),lime_panel(ext$pressure,'pressure')),
         FIGURE_FILES[5],'SHAP dependence and LIME-style local explanations')


block_bootstrap_metric <- function(z, B=500L) {
  z <- z[order(z$future_time),,drop=FALSE]
  e <- z$predicted-z$observed
  ok <- is.finite(e); e <- e[ok]
  hit <- if(all(c('interval_lower','interval_upper') %in% names(z))) {
    zz <- z[ok,,drop=FALSE]
    as.numeric(zz$observed>=zz$interval_lower & zz$observed<=zz$interval_upper)
  } else rep(NA_real_,length(e))
  n <- length(e); if(n<20L) return(NULL)
  L <- max(2L,min(n,as.integer(ceiling(n^(1/3)))))
  nb <- ceiling(n/L)
  vals <- matrix(NA_real_,B,2L)
  for(bi in seq_len(B)) {
    starts <- sample.int(max(1L,n-L+1L),nb,replace=TRUE)
    ix <- unlist(lapply(starts,function(st) st:min(n,st+L-1L)),use.names=FALSE)[seq_len(n)]
    vals[bi,1] <- sqrt(mean(e[ix]^2))
    if(all(is.finite(hit))) vals[bi,2] <- mean(hit[ix])
  }
  data.frame(RMSE= sqrt(mean(e^2)),RMSE_lower=quantile(vals[,1],.025,na.rm=TRUE),
    RMSE_upper=quantile(vals[,1],.975,na.rm=TRUE),
    coverage=if(all(is.finite(hit))) mean(hit) else NA_real_,
    coverage_lower=if(all(is.finite(hit))) quantile(vals[,2],.025,na.rm=TRUE) else NA_real_,
    coverage_upper=if(all(is.finite(hit))) quantile(vals[,2],.975,na.rm=TRUE) else NA_real_,
    n=n,block_length=L,B=B)
}
unc_rows <- list()
for(i in seq_len(nrow(SELECTION))) {
  a <- SELECTION[i,]
  z <- PRED[PRED$target==a$target & PRED$horizon==a$horizon &
    PRED$model==a$model & PRED$training==a$training,,drop=FALSE]
  if(nrow(z)<20L) next
  q <- block_bootstrap_metric(z)
  if(!is.null(q)) unc_rows[[length(unc_rows)+1L]] <- cbind(
    data.frame(target=a$target,horizon=a$horizon,model=a$model,training=a$training),q)
}
if(length(unc_rows)) writecsv(do.call(rbind,unc_rows),'heldout_block_bootstrap_uncertainty.csv')

uncertainty_panel <- function(metric, target) {
  z <- if(length(unc_rows)) do.call(rbind,unc_rows) else data.frame()
  z <- z[z$target==target,,drop=FALSE]
  if(!nrow(z)) return(plot_style(ggplot()+annotate('text',x=0,y=0,label='Insufficient held-out samples')+labs(title=paste(target,metric))))
  if(metric=='rmse') p <- ggplot(z,aes(factor(horizon),RMSE))+geom_point(size=3)+
    geom_errorbar(aes(ymin=RMSE_lower,ymax=RMSE_upper),width=.15)+
    labs(title=paste(toupper(target),'| test RMSE with 95% block-bootstrap confidence interval'),x='Horizon (min)',y='RMSE')
  else p <- ggplot(z,aes(factor(horizon),coverage))+geom_point(size=3)+
    geom_errorbar(aes(ymin=coverage_lower,ymax=coverage_upper),width=.15)+
    geom_hline(yintercept=.90,linetype=2)+scale_y_continuous(limits=c(0,1))+
    labs(title=paste(toupper(target),'| empirical interval coverage'),x='Horizon (min)',y='Coverage')
  plot_style(p)
}
interval_width_panel <- function(target) {
 z<-PRED[PRED$target==target & is.finite(PRED$interval_lower) & is.finite(PRED$interval_upper),,drop=FALSE]
 if(!nrow(z)) stopmsg('No validation-residual interval available for ',target)
 z$width<-z$interval_upper-z$interval_lower
 plot_style(ggplot(z,aes(factor(horizon),width))+geom_boxplot(fill='#8DB6D9')+
   labs(title=paste(toupper(target),'| held-out interval width'),x='Horizon (min)',y='Interval width'))
}
rapid_interval_rows <- list()
for(i in seq_len(nrow(SELECTION))) {
  a <- SELECTION[i,]
  z <- get_selected(a$target,a$horizon)$z
  ee <- if(exists('event_rows') && length(event_rows)) do.call(rbind,event_rows) else NULL
  cs <- if(length(classifier_status_rows)) do.call(rbind,classifier_status_rows) else NULL
  if(is.null(cs)) next
  cc <- cs[cs$target==a$target & cs$horizon==a$horizon,,drop=FALSE]
  if(nrow(cc)!=1L || !is.finite(cc$event_threshold[1])) next
  threshold <- cc$event_threshold[1]
  change <- z$observed-z$origin_value
  ok <- is.finite(z$observed) & is.finite(z$interval_lower) &
    is.finite(z$interval_upper) & is.finite(change)
  for(regime in c('all','rapid_rise','other')) {
    idx <- ok & switch(regime,all=rep(TRUE,nrow(z)),
                       rapid_rise=change>=threshold,other=change<threshold)
    n <- sum(idx)
    hits <- as.numeric(z$observed[idx]>=z$interval_lower[idx] &
                       z$observed[idx]<=z$interval_upper[idx])
    lower <- upper <- NA_real_
    if(n>=20L) {
      L <- max(2L,min(n,as.integer(ceiling(n^(1/3)))))
      B <- 500L
      draws <- replicate(B,{
        starts <- sample.int(max(1L,n-L+1L),ceiling(n/L),replace=TRUE)
        ix <- unlist(lapply(starts,function(st) st:min(n,st+L-1L)),
                     use.names=FALSE)[seq_len(n)]
        mean(hits[ix])
      })
      lower <- as.numeric(quantile(draws,.025,na.rm=TRUE))
      upper <- as.numeric(quantile(draws,.975,na.rm=TRUE))
    }
    rapid_interval_rows[[length(rapid_interval_rows)+1L]] <- data.frame(
      target=a$target,horizon=a$horizon,regime=regime,n=n,
      nominal_coverage=.90,empirical_coverage=if(n) mean(hits) else NA_real_,
      coverage_lower=lower,coverage_upper=upper,
      mean_interval_width=if(n) mean(z$interval_upper[idx]-z$interval_lower[idx]) else NA_real_,
      event_threshold_train=threshold)
  }
}
RAPID_INTERVAL <- if(length(rapid_interval_rows)) do.call(rbind,rapid_interval_rows) else data.frame()
writecsv(RAPID_INTERVAL,'heldout_interval_coverage_by_rapid_rise_regime.csv')
coverage_regime_panel <- function(target,regime) {
  d <- RAPID_INTERVAL[RAPID_INTERVAL$target==target & RAPID_INTERVAL$regime==regime,,drop=FALSE]
  if(!nrow(d)) stopmsg('Missing interval audit for ',target,' ',regime)
  d$horizon <- factor(d$horizon,levels=CONFIG$horizons)
  d$label <- ifelse(d$n>0,sprintf('n=%d',d$n),'n=0')
  plot_style(ggplot(d,aes(horizon,empirical_coverage))+
    geom_hline(yintercept=.90,linetype=2,color='#B44A44')+
    geom_point(size=3,na.rm=TRUE)+
    geom_errorbar(aes(ymin=coverage_lower,ymax=coverage_upper),width=.15,na.rm=TRUE)+
    geom_text(aes(y=1.055,label=label),size=2.4,fontface='bold',
              vjust=0.5,na.rm=FALSE)+
    coord_cartesian(ylim=c(0,1.12),clip='on')+
    scale_y_continuous(breaks=seq(0,1,.2),limits=c(0,1.12),
                       expand=expansion(mult=c(0.02,0.01)))+
    labs(title=paste(if(target=='temp') 'Temperature' else 'Pressure','|',
                     if(regime=='all') 'all held-out observations' else 'rapid-rise observations'),
         subtitle='Dashed: 90% target | Bars: 95% bootstrap CI | n: cases',
         x='Forecast horizon (min)',y='Empirical interval coverage')+
    theme(plot.margin=margin(10,10,12,10),
          plot.subtitle=element_text(size=7.5,margin=margin(b=5))))
}
compose4(list(coverage_regime_panel('temp','all'),
              coverage_regime_panel('pressure','all'),
              coverage_regime_panel('temp','rapid_rise'),
              coverage_regime_panel('pressure','rapid_rise')),
         FIGURE_FILES[6],'Held-out prediction interval coverage: overall and rapid-rise conditions')

skill_panel <- function(target) {
 z<-selected_test[selected_test$target==target,,drop=FALSE]
 if(!nrow(z)) stopmsg('No selected test comparison for ',target)
 z$horizon<-factor(z$horizon,levels=c(5,15,30))
 plot_style(ggplot(z,aes(horizon,test_skill_vs_best_baseline_percent,fill=test_skill_vs_best_baseline_percent>0))+
   geom_col()+geom_hline(yintercept=0,linetype=2)+
   scale_fill_manual(values=c('TRUE'='#238B57','FALSE'='#C75B52'),guide='none')+
   labs(title=paste(toupper(target),'| skill vs strongest simple baseline'),x='Horizon (min)',y='RMSE skill (%)')+
   theme(axis.title.y=element_text(margin=margin(r=3)),
         axis.text.y=element_text(margin=margin(r=2))))
}
model_baseline_panel <- function(target,h) {
 z<-MET[MET$target==target & MET$horizon==h & MET$metric=='RMSE',,drop=FALSE]
 if(!nrow(z)) stopmsg('Missing model RMSE ',target,' ',h)
 z$label<-paste(z$model,z$training,sep=' / ')
 z$label<-factor(z$label,levels=z$label[order(z$value)])
 plot_style(ggplot(z,aes(label,value,fill=model %in% c('Persistence','Causal trend')))+
   geom_col(width=.70)+coord_flip()+
   scale_x_discrete(labels=function(z) {
     z <- gsub('Trend residual XGBoost','Trend-res. XGB',z,fixed=TRUE)
     z <- gsub('Random Forest','RF',z,fixed=TRUE)
     z
   },expand=expansion(add=c(.65,.65)))+
   scale_fill_manual(values=c('TRUE'='#8B9AA8','FALSE'='#2878B5'),guide='none')+
   labs(title=paste(toupper(target),'|',h,'min held-out RMSE'),x=NULL,y='RMSE',
        subtitle='RF: Random Forest; Trend-res. XGB:\nTrend residual XGBoost')+
   theme(axis.text.y=element_text(size=7.2,lineheight=1,margin=margin(r=3)),
         plot.subtitle=element_text(size=6.5,lineheight=1.05,margin=margin(b=5)),
         plot.margin=margin(8,8,10,8)))
}
compose4(list(skill_panel('temp'),skill_panel('pressure'),
              model_baseline_panel('temp',15),model_baseline_panel('pressure',15)),
         FIGURE_FILES[7],'Does machine learning add measurable predictive value?')

shift_distribution_panel <- function(v) {
 if(!v %in% names(dat)) stopmsg('Missing shift variable ',v)
 z<-data.frame(value=dat[[v]],partition=partition)
 z<-z[is.finite(z$value),,drop=FALSE]
 plot_style(ggplot(z,aes(value,fill=partition))+geom_density(alpha=.30)+
  scale_fill_manual(values=c(train='#2878B5',validation='#E69F00',test='#CC6677'))+
  labs(title=paste(v,'| chronological distribution'),x=v,y='Density',fill='Partition'))
}
shift_ratio_panel <- function() {
 z<-selected_test
 z$horizon<-factor(z$horizon,levels=c(5,15,30))
 plot_style(ggplot(z,aes(horizon,validation_test_rmse_ratio,group=target,color=target))+
  geom_hline(yintercept=1,linetype=2)+geom_hline(yintercept=CONFIG$drift_warn_ratio,linetype=3)+
  geom_point(size=3)+geom_line()+labs(title='Validation-to-test RMSE ratio',x='Horizon (min)',y='Test RMSE / validation RMSE',color='Target'))
}
compose4(list(shift_distribution_panel('temp'),shift_distribution_panel('pressure'),
              shift_distribution_panel('temp_rate1'),shift_ratio_panel()),
         FIGURE_FILES[8],'Temporal distribution shift and out-of-sample generalization')

transition_panel <- function(target,h) {
 z<-get_selected(target,h)$z
 z$regime<-ifelse(z$observed-z$origin_value>=0,'Non-decreasing','Cooling / decreasing')
 z$error<-z$predicted-z$observed
 plot_style(ggplot(z,aes(future_time,error,color=regime))+geom_point(alpha=.45,size=1.2)+
  geom_hline(yintercept=0,linetype=2)+
  labs(title=paste(toupper(target),'| ',h,'min error by observed regime'),x='Future time (min)',y='Forecast error',color='Observed regime'))
}
regime_summary_panel <- function() {
 z <- selreg[selreg$regime %in% c('rapid_rise','other') &
             is.finite(selreg$RMSE),,drop=FALSE]
 if(!nrow(z)) stopmsg('No valid selected regime metrics to plot')
 if(anyDuplicated(z[,c('target','horizon','regime')]))
   stopmsg('Multiple RMSE values for one selected regime bar')
 z$regime <- factor(z$regime,levels=c('other','rapid_rise'),
                    labels=c('Other','Rapid rise'))
 z$target <- factor(z$target,levels=c('pressure','temp'),
                    labels=c('Pressure (bar)','Temperature (°C)'))
 z$horizon <- factor(z$horizon,levels=CONFIG$horizons,
                     labels=paste(CONFIG$horizons,'min'))
 plot_style(ggplot(z,aes(regime,RMSE,fill=regime))+
  geom_col(position='identity',width=.75)+
  facet_grid(target~horizon,scales='free_y',drop=FALSE)+
  scale_fill_manual(values=c('Other'='#F8766D','Rapid rise'='#00BFC4'))+
  labs(title='Held-out regime-stratified RMSE',
       subtitle='Validation-selected configurations only',
       x='Observed regime',y='RMSE',fill='Regime')+
  theme(axis.text.x=element_text(angle=35,hjust=1,size=6.5),
        strip.text=element_text(size=6.5)))
}
event_outcomes_panel <- function() {
  if(exists('episode_summary_rows') && length(episode_summary_rows)) {
    d <- do.call(rbind,episode_summary_rows)
    d$label <- paste(ifelse(d$target=='temp','Temperature','Pressure'),
                     paste0(d$horizon,' min'))
    k <- rbind(data.frame(label=d$label,measure='Detected',count=d$detected_episodes),
               data.frame(label=d$label,measure='Missed',count=d$missed_episodes),
               data.frame(label=d$label,measure='False alarms',count=d$false_alarm_episodes))
    k$measure <- factor(k$measure,levels=c('Detected','Missed','False alarms'))
    return(plot_style(ggplot(k,aes(label,count,fill=measure))+
      geom_col(position='dodge',width=.75)+coord_flip()+
      labs(title='Held-out event-level detection and false alarms',
           subtitle='Only detectors qualified on training and validation',
           x=NULL,y='Distinct episodes',fill='Episode outcome')))
  }
  cs <- if(length(classifier_status_rows)) do.call(rbind,classifier_status_rows) else NULL
  if(is.null(cs)) stopmsg('No classifier qualification audit available')
  cs$label <- paste(ifelse(cs$target=='temp','Temperature','Pressure'),
                    paste0(cs$horizon,' min'))
  cs$qualified <- cs$status=='PASSED_EPISODE_VALIDATION_GATE_TEST_AUDIT_ONLY'
  cs$qualified[is.na(cs$qualified)] <- FALSE
  cs$status_label <- ifelse(cs$qualified,'Qualified','Not qualified')
  plot_style(ggplot(cs,aes(x=label,y=1,fill=status_label))+
    geom_col(width=.65)+coord_flip()+
    scale_fill_manual(values=c('Not qualified'='#C75B52','Qualified'='#238B57'))+
    scale_y_continuous(breaks=NULL)+
    labs(title='Event-detector qualification on development data',
         subtitle='Unqualified detectors: no held-out\nrecall or lead-time claim',
         x=NULL,y=NULL,fill='Validation gate'))
}
if(exists('episode_summary_rows') && length(episode_summary_rows)) {
  ev <- do.call(rbind,episode_summary_rows)
  writecsv(ev,'manuscript_qualified_event_episode_metrics.csv')
} else {
  logmsg('No validation-qualified event detector: episode recall, false alarms, and warning lead time cannot be established on held-out data.')
}

mining_scope_panel <- function() {
 d<-data.frame(x=1:4,y=1,label=c('Battery-powered underground
vehicles and equipment',
  'Potential thermal monitoring
for battery management',
  'ARC data inform laboratory
sensor-response modelling',
  'Field deployment requires
vehicle tests and validation'))
 plot_style(ggplot(d,aes(x,y,label=label))+geom_label(size=3.0,fill='#E8EEF3',label.size=.4)+
  scale_x_continuous(limits=c(.5,4.5),breaks=NULL)+scale_y_continuous(limits=c(.5,1.5),breaks=NULL)+
  labs(title='Mining relevance: application pathway, not field validation',x=NULL,y=NULL)+
  theme(axis.text=element_blank(),axis.ticks=element_blank(),panel.grid=element_blank()))
}
compose4(list(transition_panel('temp',5),transition_panel('temp',15),
              regime_summary_panel(),event_outcomes_panel()),
         FIGURE_FILES[9],'Heating–cooling transitions and event-detector qualification')

horizon_summary <- selected_test[,intersect(c('target','horizon','model','training',
  'validation_rmse','test_rmse','persistence_rmse','test_causal_trend_rmse',
  'best_test_baseline_rmse','test_skill_vs_best_baseline_percent'),
  names(selected_test)),drop=FALSE]
horizon_summary$target_label <- ifelse(horizon_summary$target=='temp',
  'Temperature (°C)','Pressure (bar)')
horizon_summary$horizon_label <- paste0(horizon_summary$horizon,' min')
horizon_summary$forecast_scope <- 'Laboratory ARC forecasting; not verified thermal-runaway onset prediction'
writecsv(horizon_summary,'forecast_horizon_thermal_safety_summary.csv')
horizon_rmse_panel <- function(target) {
  z <- horizon_summary[horizon_summary$target==target &
    is.finite(horizon_summary$test_rmse),,drop=FALSE]
  if(!nrow(z)) stopmsg('Missing held-out horizon results for ',target)
  z$horizon_label <- factor(z$horizon_label,levels=paste0(CONFIG$horizons,' min'))
  long <- rbind(data.frame(horizon_label=z$horizon_label,
     RMSE=z$test_rmse,series='Validation-selected forecast'),
    data.frame(horizon_label=z$horizon_label,
     RMSE=z$best_test_baseline_rmse,series='Strongest simple baseline'))
  plot_style(ggplot(long,aes(horizon_label,RMSE,fill=series))+
    geom_col(position=position_dodge(width=.75),width=.65)+
    scale_fill_manual(values=c('Validation-selected forecast'='#2878B5',
                               'Strongest simple baseline'='#E69F00'))+
    labs(title=paste(if(target=='temp') 'Temperature' else 'Pressure',
      '| independent held-out RMSE'),x='Forecast horizon',
      y=if(target=='temp') 'RMSE (°C)' else 'RMSE (bar)',fill=NULL)+
    theme(axis.title.y=element_text(margin=margin(r=3)),
          axis.text.y=element_text(margin=margin(r=2))))
}
horizon_skill_panel <- function() {
  z <- horizon_summary[is.finite(horizon_summary$test_skill_vs_best_baseline_percent),,drop=FALSE]
  if(!nrow(z)) stopmsg('Missing held-out skill scores')
  z$horizon_label <- factor(z$horizon_label,levels=paste0(CONFIG$horizons,' min'))
  plot_style(ggplot(z,aes(horizon_label,test_skill_vs_best_baseline_percent,
                          color=target_label,group=target_label))+
    geom_hline(yintercept=0,linetype=2,color='grey40')+
    geom_line(linewidth=.85)+geom_point(size=3)+
    labs(title='Incremental skill over the strongest baseline',
      subtitle='Positive values indicate improvement; negative values indicate no added skill',
      x='Forecast horizon',y='Held-out RMSE skill (%)',color='Forecast target'))
}
horizon_model_panel <- function() {
  z <- horizon_summary
  z$label <- paste(ifelse(z$target=='temp','Temperature','Pressure'),z$horizon_label)
  z$label <- factor(z$label,levels=c(paste('Temperature',paste0(CONFIG$horizons,' min')),
                                      paste('Pressure',paste0(CONFIG$horizons,' min'))))
  z$model_label <- paste(z$model,z$training,sep=' / ')
  plot_style(ggplot(z,aes(label,model_label))+
    geom_point(size=4,color='#2878B5')+coord_flip()+
    labs(title='Models selected before held-out evaluation',
      subtitle='Selection is based on development data, not test performance',
      x=NULL,y='Selected method'))
}
compose4(list(horizon_rmse_panel('temp'),horizon_rmse_panel('pressure'),
              horizon_skill_panel(),horizon_model_panel()),
         FIGURE_FILES[10],
         'Forecast horizon assessment: temperature, pressure and baseline comparison')

if(exists('assessment') && is.data.frame(assessment)) {
  evidence <- assessment
  evidence$forecast_beats_best_baseline <- if(
    'test_skill_vs_best_baseline_percent' %in% names(evidence))
      is.finite(evidence$test_skill_vs_best_baseline_percent) &
      evidence$test_skill_vs_best_baseline_percent > 0 else NA
  evidence$event_detector_qualified <- if('status' %in% names(evidence))
      !is.na(evidence$status) &
      evidence$status == 'PASSED_EPISODE_VALIDATION_GATE_TEST_AUDIT_ONLY' else NA
  evidence$claim_scope <- ifelse(
    !is.na(evidence$event_detector_qualified) &
      evidence$event_detector_qualified,
    'Validation-qualified rapid-rise screening; inspect independent test episode metrics',
    'Temperature/pressure forecasting only; no qualified rapid-rise detector')
  writecsv(evidence,'manuscript_forecasting_and_safety_evidence.csv')
}
writeLines(c('Study: Predictive Thermal Safety Assessment of Lithium-Ion Batteries for Mining Applications Using Explainable Machine Learning.',
             'Forecasts are produced independently for 5, 15 and 30 minutes for both temperature and pressure.',
             'Forecast_Horizon_Thermal_Safety_Assessment.png summarizes cross-horizon held-out errors and selected models.',
             'Ten four-panel A4 publication figures (600-dpi PNG only): 5/15/30-minute model forecasts, held-out errors, SHAP/LIME explanations, uncertainty, baseline skill, temporal shift, transitions, and cross-horizon assessment:',
             FIGURE_FILES,
             'Model selection uses validation RMSE and must beat the BEST of persistence and causal trend by the minimum gain; tuning uses training-only expanding CV.',
             'Report validation_selected_heldout_performance.csv as the primary results, never test-best candidate.',
             'Inspect validation_test_baseline_shift_audit.csv for quantified train/validation/test baseline shift; this is diagnostic only.',
             'Validation-to-test RMSE ratio warnings flag distribution shift; no test results are used to tune models.',
             'Dedicated classifier thresholds are selected using episode-level precision/recall on purged training-only OOF folds; validation is an episode-level qualification gate.',
             'Event-aware rolling-origin folds use TRAIN only and are purged; event probability thresholds minimize false alarm episodes subject to episode-level recall/precision gates.',
             'Classifier fold performance is in event_classifier_rolling_origin_ml_cv.csv; this is actual ML evaluation, not only baseline CV.',
             'Event outputs are exploratory rapid-rise screening; they are not verified thermal-runaway onset detection.',
             'No detector is called qualified unless purged training OOF and independent validation episode gates both pass.',
             'Predictive uncertainty bands use validation residuals (nominal 90% empirical residual band, not a formal conformal guarantee); test coverage is audit-only.',
             'Serial dependence, regime shift, and final refitting can invalidate nominal interval coverage; bands are not safety guarantees.',
             'A no-event validation window cannot qualify a detector; validation qualification requires at least one distinct event episode and episode-level recall/precision gates.',
             'Unqualified detectors have NA deployment candidate and threshold; diagnostic choices are in separately labeled columns.',
             'validation_event_selected_heldout_screening.csv reports the independently validation-selected alarm model.',
             'heldout_escalation_screening.csv uses frozen validation-calibrated alarm cutoffs, not test-optimized thresholds.',
             'Inspect train_validation_test_distribution_audit.csv for regime shift and validation/test baseline differences.',
             'Training/validation/test metrics are in original physical units; prediction targets are physical-unit changes.',
             'All future targets are prohibited from crossing acquisition gaps.',
             'heldout_regime_metrics.csv uses TRAIN-derived rapid-rise thresholds.',
             'heldout_escalation_screening.csv is a threshold screening analysis, NOT verified thermal runaway onset detection.',
              'Shrinkage toward persistence is chosen using purged training CV only.',
             'All time-series predictors use only current or past measurements.',
             'Research scope: laboratory ARC-based predictive thermal-safety assessment with potential mining-application relevance; not field validation in mining vehicles.',
             'The exact onset time of thermal runaway is NOT a supervised regression target; no thermal-runaway onset prediction is claimed.',
             'Test observations are never used for fitting or hyperparameter selection.',
             'A model with high R2 but worse RMSE than the strongest baseline has not demonstrated forecasting skill.',
             'The equal-weight ensemble has fixed weights; no validation-fitted ensemble weights are used.',
             'Episode-level classifier qualification uses training OOF episode precision/recall and a separate validation episode gate.',
             'A validation-qualified detector is not deployment validated; held-out episode outcomes are an independent final audit.',
              'Tuning cannot guarantee improvement on the untouched held-out test.',
             'A single ARC experiment is not independent external validation. Leakage safeguards reduce risk but cannot guarantee absence of overfitting.',
             'The fixed causal-trend baseline uses historical 8-step rates, clipped to prespecified bounds.',
             'LIME-style means a local ridge surrogate, not the lime R package.',
             'SHAP is exact TreeSHAP for the tuned XGBoost change prediction.',
             'Unavailable optional models are omitted, not fabricated.'),
           file.path(OUT,'README_RESULTS.txt'))
missing_fig <- FIGURE_FILES[!file.exists(file.path(OUT,FIGURE_FILES))]
if(length(missing_fig)) stopmsg('Missing PNG figures: ',paste(missing_fig,collapse=', '))
sizes <- file.info(file.path(OUT,FIGURE_FILES))$size
if(any(!is.finite(sizes)|sizes<10000)) stopmsg('At least one PNG is empty or truncated.')
logmsg('Completed: ten four-panel PNG figures and essential CSVs saved to ',OUT)


# Held-out test event labels are used for evaluation only, never selection.
