options(stringsAsFactors = FALSE)
args <- commandArgs(trailingOnly = TRUE)
root_arg <- grep('^--root=', args, value = TRUE)
ROOT <- if (length(root_arg)) sub('^--root=', '', root_arg[1]) else
  'C:/Users/24521/Downloads/Mortgage-Risk'
ROOT <- normalizePath(ROOT, winslash = '/', mustWork = TRUE)
TRAIN_DIR <- file.path(ROOT, '3_training_and_prediction')
DATA_DIR <- file.path(ROOT, '1_data_set', 'data', 'processed', 'freddie_mac')

if (!file.exists(file.path(DATA_DIR, 'data_window_2022.rds'))) {
  DATA_DIR <- file.path(ROOT, '1_data_set', 'data', 'processed')
  warning('Using processed/ directly; verify that these windows are Freddie Mac.')
}
YEARS <- 2017:2022
MODELS <- c('Logistic_regression', 'GPBoost_spatial', 'GPBoost_spatio_temporal',
            'LightGBM', 'SVC', 'Random_Forest')
N_BINS <- 20L
EPS <- 1e-15
ALLOW_PARTIAL <- '--allow-partial' %in% args
REQUIRE_ID <- '--require-id' %in% args
INSPECT <- '--inspect' %in% args

OUT <- file.path(ROOT, '4_evaluation', 'results')
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
stopifnot(dir.exists(OUT))
if (file.exists(file.path(OUT,'RUN_COMPLETE.txt'))) unlink(file.path(OUT,'RUN_COMPLETE.txt'))
cat('Evaluation output: ', OUT, '\n', sep = '')
writeLines(capture.output(sessionInfo()), file.path(OUT, 'sessionInfo.txt'))
write_csv <- function(x, name) utils::write.csv(x, file.path(OUT, name), row.names = FALSE, na = '')
fail <- function(...) stop(..., call. = FALSE)
check <- function(ok, ...) if (!isTRUE(ok)) fail(...)
read_rds <- function(path) {
  check(file.exists(path), 'Missing file: ', path)
  readRDS(path)
}

field <- function(x, keys) {
  for (k in keys) if (k %in% names(x) && !is.null(x[[k]])) return(x[[k]])
  NULL
}
vec <- function(x) {
  if (is.data.frame(x) || is.matrix(x)) {
    check(NCOL(x) == 1L, 'Expected one column, not a multi-column matrix')
    x <- if (is.data.frame(x)) x[[1L]] else x[, 1L]
  }
  check(is.atomic(x) && is.null(dim(x)), 'Expected atomic vector')
  x
}
num <- function(x) {
  x <- vec(x)
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}
ids <- function(x) {
  x <- vec(x)
  z <- as.character(x)
  check(!anyNA(z) && all(nzchar(z)), 'Missing or empty loan ID')
  z
}
year_of <- function(x) {
  x <- vec(x)
  if (inherits(x, c('Date','POSIXt'))) return(as.integer(format(x, '%Y')))
  z <- as.character(x)
  check(all(!is.na(z) & grepl('^[0-9]{4}($|[-/])', z)), 'Unrecognized year/date encoding')
  as.integer(substr(z, 1, 4))
}
prob <- function(x) {
  z <- num(x)
  check(length(z) > 0 && all(is.finite(z) & z >= 0 & z <= 1),
        'Invalid PD: empty, NA/Inf or outside [0,1]. No clipping except log loss.')
  z
}
labels <- function(x) {
  z <- num(x)
  check(length(z) > 0 && all(z %in% c(0, 1)), 'Invalid binary labels')
  z
}
same_num <- function(a, b, tol = 0) {
  length(a) == length(b) && all(is.finite(a)) && all(is.finite(b)) &&
    all(abs(a-b) <= tol * pmax(1, abs(b)))
}
read_window <- function(y, want = y) {
  f <- file.path(DATA_DIR, sprintf('data_window_%d.rds', y))
  d <- read_rds(f)
  check(is.list(d) && !is.null(d$X) && !is.null(d$Y) && !is.null(d$ID), 'Window missing X/Y/ID: ', f)
  yr <- year_of(d$X$date_versioning)
  yy <- labels(d$Y); id <- ids(d$ID)
  check(length(yr) == length(yy) && length(yr) == length(id) && nrow(d$X) == length(yr), 'X/Y/ID mismatch: ', f)
  check(identical(sort(unique(yr)), 2011:y), 'Unexpected cumulative years: ', f)
  check(!anyDuplicated(paste(yr, id, sep = '|')), 'Duplicate loan-year: ', f)
  upb <- num(d$X$current_upb)
  check(length(upb) == length(yr), 'Missing current_upb: ', f)
  out <- lapply(want, function(k) {
    i <- which(yr == k)
    check(length(i) > 0 && length(unique(yy[i])) == 2L, 'Missing year or only one class: ', k)
    data.frame(id = id[i], y = yy[i], upb = upb[i], row_index = i,
               x_coord = num(d$X$X_centroid)[i], y_coord = num(d$X$Y_centroid)[i])
  })
  names(out) <- as.character(want)
  attr(out, "n_train_reference") <- setNames(vapply(want, function(k) sum(yr < k), numeric(1)), as.character(want))
  out
}

ref <- read_window(2022L, YEARS)
for (yr in YEARS[YEARS != 2022L]) {
  a <- read_window(yr)[[1L]]; b <- ref[[as.character(yr)]]
  check(identical(a$id, b$id) && identical(a$y, b$y) && identical(a$row_index, b$row_index) &&
          same_num(a$upb, b$upb, 1e-10) && same_num(a$x_coord, b$x_coord, 1e-10) &&
          same_num(a$y_coord, b$y_coord, 1e-10),
        'Annual vs cumulative window mismatch for ', yr, '. Cannot safely align positional predictions.')
  rm(a,b); invisible(gc())
}
counts <- do.call(rbind, lapply(YEARS, function(yr) {
  a <- ref[[as.character(yr)]]
  data.frame(pred_year=yr, n_test=nrow(a), n_defaults=sum(a$y), default_rate=mean(a$y))
}))
write_csv(counts, 'test_population.csv')
print(counts, row.names = FALSE)

cache <- new.env(parent = emptyenv())
combined <- function(model, filename) {
  path <- file.path(TRAIN_DIR, model, 'data', filename)
  if (!exists(path, envir=cache, inherits=FALSE)) assign(path, read_rds(path), envir=cache)
  get(path, envir=cache, inherits=FALSE)
}
slot <- function(x, year) {
  z <- field(x, c(paste0('pred_year_', year), as.character(year)))
  if (!is.null(z)) z else x
}
P_KEYS <- c('pred_response_mean','p_default','pred_prob','prob_default','probability','pred_probs','predicted_probability','pd')
ID_KEYS <- c('loan_id','ID','id','loan_number','test_id','loan_ids','ID_test','test_ids','id_test','loan_id_test')
Y_KEYS <- c('real_defaults','y_true','Y_true','actual_default','Y_test','y_test','actual','default','Y')
YEAR_KEYS <- c('prediction_year','test_year','pred_year','date_versioning','year')
subset_year <- function(x, yr) {
  y <- field(x, YEAR_KEYS)
  if (is.null(y)) return(x)
  y <- year_of(y)
  if (length(y) == 1L && !is.data.frame(x)) {
    check(y == yr, 'Wrong year in prediction metadata'); return(x)
  }
  check(is.data.frame(x) && length(y) == nrow(x), 'Unexpected year field structure')
  x[y == yr, , drop=FALSE]
}
load_pred <- function(m, yr) {
  dir <- file.path(TRAIN_DIR, m, 'data')
  if (m == 'Random_Forest') {
    f <- file.path(dir, sprintf('predictions_%d.rds', yr))
    if (file.exists(f)) {
      raw <- read_rds(f)
      check(!isTRUE(field(raw, 'diagnostic_only')), 'RF diagnostic-only predictions')
      t <- field(raw, 'predictions'); if (is.null(t)) t <- raw
    } else {
      f <- file.path(dir, sprintf('predictions_%d.csv', yr))
      check(file.exists(f), 'Missing RF annual prediction RDS/CSV')
      t <- utils::read.csv(f, colClasses=c(loan_id='character'), check.names=FALSE)
    }
    return(list(obj=subset_year(as.data.frame(t), yr), source=f))
  }
  if (m == 'LightGBM') {
    f <- file.path(dir, sprintf('pred_%d.rds', yr))
    if (file.exists(f)) t <- slot(read_rds(f), yr) else {
      f <- file.path(dir, 'combined_predictions_paper.rds')
      t <- slot(combined(m, basename(f)), yr)
    }
    check(is.data.frame(t) || is.matrix(t), 'LightGBM expects ID/Y_true/pred_prob table')
    return(list(obj=subset_year(as.data.frame(t), yr), source=f))
  }
  f <- file.path(dir, paste0('prediction_', m, '.rds'))
  if (file.exists(f)) {
    raw <- combined(m, basename(f))
    t <- field(raw, c(paste0('pred_year_',yr), as.character(yr)))
    check(!is.null(t), 'Missing annual slot in combined RDS: ', yr)
  } else {
    f <- file.path(dir, sprintf('prediction_%d.rds', yr))
    t <- slot(read_rds(f), yr)
  }
  if (m == 'SVC') {
    audit_file <- file.path(dir, 'prediction_alignment_SVC.csv')
    if (!exists('svc_audit', envir=cache, inherits=FALSE)) {
      check(file.exists(audit_file), 'Missing SVC alignment CSV')
      assign('svc_audit', utils::read.csv(audit_file, colClasses=c(loan_id='character'),check.names=FALSE), envir=cache)
    }
    a <- subset_year(get('svc_audit', envir=cache), yr)
    pp <- prob(field(t, P_KEYS))
    check(identical(as.integer(a$test_row), seq_along(pp)), 'SVC test_row not in RDS order')
    check(same_num(pp, prob(a$pred_response_mean), 1e-12), 'SVC RDS and alignment CSV PD differ')
    a$pred_response_mean <- pp
    return(list(obj=a, source=paste(f, audit_file, sep=' + ')))
  }
  list(obj=t, source=f)
}
align_pred <- function(m, yr, obj, r) {
  p0 <- field(obj, P_KEYS)
  if (is.null(p0) && is.numeric(obj) && is.null(dim(obj))) p0 <- obj
  check(!is.null(p0), 'No recognized PD column; fields: ', paste(names(obj),collapse=', '))
  p <- prob(p0)
  check(length(p) == nrow(r), 'Test count mismatch: predicted=', length(p), ', reference=', nrow(r))
  pid <- field(obj, ID_KEYS); py <- field(obj, Y_KEYS)
  if (m %in% c('LightGBM','Random_Forest','SVC')) check(!is.null(py), 'Required observed labels absent')
  idx <- field(obj, c('row_index','original_rds_row'))
  pu <- field(obj, c('current_upb','liabilities'))
  co <- field(obj, 'coords_test')
  if (!is.null(pid)) {
    pid <- ids(pid)
    check(length(pid)==length(p) && !anyDuplicated(pid), 'Duplicate or invalid prediction IDs')
    ord <- match(r$id, pid)
    check(!anyNA(ord), 'Loan ID mismatch against Freddie Mac; check dataset/version (especially LightGBM).')
    method <- 'loan_id'
  } else {
    check(!m %in% c('LightGBM','Random_Forest','SVC'), 'Required loan IDs absent')
    check(!REQUIRE_ID, 'No loan ID; --require-id rejects positional alignment')
    ord <- seq_along(p)
    method <- 'position_only'
  }
  if (!is.null(py)) {
    y <- labels(py)
    check(length(y)==length(p) && identical(y[ord],r$y), 'Actual labels do not match reference')
  }
  if (!is.null(idx)) {
    check(length(idx)==length(p) && same_num(num(idx)[ord], r$row_index), 'Original RDS row indices mismatch')
  }
  if (!is.null(pu)) check(same_num(num(pu)[ord],r$upb,1e-9), 'UPB mismatch')
  if (!is.null(co)) {
    co <- as.matrix(co)
    check(nrow(co)==length(p) && ncol(co)>=2, 'Bad coordinates shape')
    check(same_num(as.numeric(co[ord,ncol(co)-1L]),r$x_coord,1e-9) &&
            same_num(as.numeric(co[ord,ncol(co)]),r$y_coord,1e-9),'Coordinate mismatch')
  }
  
  if (m == 'GPBoost_spatio_temporal' && !is.null(obj$pred_latent_coords) && !is.null(obj$b_to_obs)) {
    cc <- as.matrix(obj$pred_latent_coords); ii <- num(obj$b_to_obs)
    check(length(ii)==length(p) && all(is.finite(ii) & ii==floor(ii) & ii>=1 & ii<=nrow(cc)) && ncol(cc)>=2,
          'Invalid latent-to-observation mapping')
    check(same_num(as.numeric(cc[ii[ord],ncol(cc)-1L]),r$x_coord,1e-9) &&
            same_num(as.numeric(cc[ii[ord],ncol(cc)]),r$y_coord,1e-9),'Latent coordinate mismatch')
    if (ncol(cc)==3L) check(all(cc[ii[ord],1L]==yr), 'Latent year mismatch')
    co <- cc
  }
  if (method == 'position_only') {
    method <- if (!is.null(py) || !is.null(co) || !is.null(idx) || !is.null(pu)) 'position_cross_checked' else 'position_unverified'
    warning(m, ' ',yr, ': ',method, '; not proven by unique loan ID. Confirm original training data/order.')
  }
  list(p=p[ord], method=method, label_checked=!is.null(py), row_checked=!is.null(idx),
       coord_checked=!is.null(co), upb_checked=!is.null(pu))
}

preds <- setNames(vector('list',length(MODELS)), MODELS)
audit <- list()
for (m in MODELS) {
  preds[[m]] <- list()
  for (yr in YEARS) {
    k <- as.character(yr); r <- ref[[k]]; src <- ''
    rec <- data.frame(model=m,pred_year=yr,n_reference=nrow(r),n_prediction=NA_integer_,
                      status='FAIL',alignment='',label_checked=FALSE,row_checked=FALSE,
                      coord_checked=FALSE,upb_checked=FALSE,source='',message='')
    tryCatch({
      o <- load_pred(m,yr); src <- o$source
      pp <- field(o$obj,P_KEYS); if (!is.null(pp)) rec$n_prediction <- length(pp)
      z <- align_pred(m,yr,o$obj,r)
      preds[[m]][[k]] <- z$p
      rec$n_prediction <- length(z$p); rec$status <- 'PASS'
      rec$alignment <- z$method; rec$label_checked <- z$label_checked
      rec$row_checked <- z$row_checked; rec$coord_checked <- z$coord_checked; rec$upb_checked <- z$upb_checked
      if (z$method != 'loan_id') rec$message <- 'Conditional: confirm same original loan order; no unique ID proof.'
    }, error=function(e) rec$message <<- conditionMessage(e))
    rec$source <- src
    audit[[length(audit)+1L]] <- rec
    cat(m, yr, rec$status, rec$alignment, rec$message,'\n')
  }
  rm(list=ls(cache,all.names=TRUE),envir=cache); invisible(gc())
}
audit <- do.call(rbind,audit)
write_csv(audit,'alignment_audit.csv')
write_csv(audit[audit$status!='PASS',,drop=FALSE],'failed_inputs.csv')
if (INSPECT) {cat('Audit-only mode. See alignment_audit.csv\n'); quit(save='no',status=if(any(audit$status!='PASS')) 1L else 0L)}
complete <- MODELS[vapply(preds,function(x) all(as.character(YEARS) %in% names(x)), logical(1))]
if (length(complete) != length(MODELS) && !ALLOW_PARTIAL)
  fail('Input audit failed. No official comparison generated. See ',OUT,'/alignment_audit.csv. Fix inputs or use --allow-partial for diagnostics.')
check(length(complete)>0,'No model has all six valid years')
MODE <- if (length(complete)==length(MODELS)) 'ALL_SIX' else 'PARTIAL_DIAGNOSTIC'
active_audit <- audit[audit$model %in% complete,,drop=FALSE]
conditional <- any(active_audit$alignment!='loan_id')
if (!requireNamespace('ROCR',quietly=TRUE)) fail('Install ROCR: install.packages("ROCR")')
HAS_H <- requireNamespace('hmeasure',quietly=TRUE)
if (!HAS_H) fail('Install hmeasure: install.packages("hmeasure"). Required for paper Table 2.')

pool <- unlist(preds[complete], use.names=FALSE)
q <- as.numeric(quantile(pool,probs=seq_len(N_BINS-1L)/N_BINS,type=7,names=FALSE))
breaks <- sort(unique(c(-Inf,q,Inf)))
rm(pool); invisible(gc())
nb <- length(breaks)-1L
write_csv(data.frame(bin=seq_len(nb), lower=breaks[-length(breaks)], upper=breaks[-1]),'calibration_bins.csv')
calib <- function(y,p) {
  b <- as.integer(cut(p,breaks=breaks,right=TRUE,include.lowest=TRUE))
  check(!anyNA(b),'Calibration bin assignment failed')
  n <- tabulate(b,nbins=nb)
  out <- data.frame(bin=seq_len(nb),n=n,mean_pd=NA_real_,actual_rate=NA_real_)
  for (i in which(n>0)) {sel <- b==i; out$mean_pd[i]<-mean(p[sel]); out$actual_rate[i]<-mean(y[sel])}
  out
}
metric <- function(m,yr,y,p,upb) {
  ro <- ROCR::prediction(p,as.character(y),label.ordering=c('0','1'))
  auc <- ROCR::performance(ro,'auc')@y.values[[1L]]
  aucpr <- ROCR::performance(ro,'aucpr')@y.values[[1L]]
  pc <- pmin(pmax(p,EPS),1-EPS)
  h <- if (HAS_H) tryCatch(as.numeric(hmeasure::HMeasure(y,p,severity.ratio=NA)$metrics['H']),error=function(e){warning(m,' ',yr,' H-measure: ',conditionMessage(e));NA_real_}) else NA_real_
  c <- calib(y,p)
  ece <- sum(c$n*abs(c$mean_pd-c$actual_rate),na.rm=TRUE)/length(y)
  base_brier <- mean(y)*(1-mean(y))
  valid_upb <- length(upb)==length(y) && all(is.finite(upb)&upb>=0)
  data.frame(model=m,pred_year=yr,n_test=length(y),n_defaults=sum(y),default_rate=mean(y),mean_pd=mean(p),
             auc=auc,aucpr=aucpr,binary_logloss=-mean(y*log(pc)+(1-y)*log1p(-pc)),
             brier_score=mean((p-y)^2),h_measure=h,exp_calib_err=ece,
             calibration_bias=mean(p)-mean(y),n_pd_zero=sum(p==0),n_pd_one=sum(p==1),
             brier_skill_expost=if(base_brier>0) 1-mean((p-y)^2)/base_brier else NA_real_,
             actual_defaulted_upb=if(valid_upb) sum(upb*y) else NA_real_,
             expected_defaulted_upb=if(valid_upb) sum(upb*p) else NA_real_)
}
rows <- list(); bins_rows <- list()
for(m in complete) for(yr in YEARS) {
  k <- as.character(yr); r <- ref[[k]]; p <- preds[[m]][[k]]
  rows[[length(rows)+1L]] <- metric(m,yr,r$y,p,r$upb)
  bins_rows[[length(bins_rows)+1L]] <- data.frame(model=m,pred_year=yr,calib(r$y,p))
  cat('Evaluated:',m,yr,'\n')
}
all_eval <- do.call(rbind,rows); calibration <- do.call(rbind,bins_rows)
all_eval$alignment <- active_audit$alignment[match(paste(all_eval$model,all_eval$pred_year),paste(active_audit$model,active_audit$pred_year))]
all_eval$run_scope <- MODE
all_eval$conditional_alignment <- conditional
write_csv(all_eval,'eval_all_models.csv'); saveRDS(all_eval,file.path(OUT,'eval_all_models.rds'))
write_csv(calibration,'calibration_by_year.csv')
for(m in complete) {
  d <- all_eval[all_eval$model==m,,drop=FALSE]
  saveRDS(d,file.path(OUT,paste0('eval_',m,'.rds')))
  write_csv(d,paste0('eval_',m,'.csv'))
}
PAPER_METRICS <- c('auc','h_measure','binary_logloss','brier_score','exp_calib_err')
METRICS <- c(PAPER_METRICS,'aucpr')
check(all(is.finite(as.matrix(all_eval[PAPER_METRICS]))), 'A paper metric failed; inspect eval_all_models.csv before publishing.')
mean_strict <- function(x) if(anyNA(x)) NA_real_ else mean(x)
summary_for <- function(yrs) do.call(rbind,lapply(complete,function(m){
  d <- all_eval[all_eval$model==m & all_eval$pred_year %in% yrs,,drop=FALSE]
  data.frame(model=m, n_years=nrow(d), n_test=sum(d$n_test), n_defaults=sum(d$n_defaults),
             as.list(vapply(d[METRICS],mean_strict,numeric(1))),check.names=FALSE)
}))
summary <- summary_for(YEARS)
summary <- summary[order(-summary$auc),,drop=FALSE]

for(k in METRICS) summary[[paste0('rank_',k)]] <- rank(if(k %in% c('auc','aucpr','h_measure')) -summary[[k]] else summary[[k]], ties.method='min',na.last='keep')
summary$run_scope <- MODE; summary$conditional_alignment <- conditional
write_csv(summary,'summary_macro_2017_2022.csv')
ex2020 <- summary_for(setdiff(YEARS,2020L))
ex2020$run_scope <- MODE; ex2020$conditional_alignment <- conditional
write_csv(ex2020,'summary_macro_excluding_2020.csv')
write_csv(all_eval[all_eval$pred_year==2020L,,drop=FALSE],'covid_2020.csv')

pooled <- do.call(rbind,lapply(complete,function(m){
  yy<-unlist(lapply(ref,`[[`,'y'),use.names=FALSE)
  pp<-unlist(preds[[m]][as.character(YEARS)],use.names=FALSE)
  uu<-unlist(lapply(ref,`[[`,'upb'),use.names=FALSE)
  metric(m,NA_integer_,yy,pp,uu)
}))
pooled$run_scope <- MODE; pooled$conditional_alignment <- conditional
write_csv(pooled,'summary_pooled_2017_2022.csv')

PLOT_DIR<-file.path(OUT,'plots'); dir.create(PLOT_DIR,showWarnings=FALSE)
cols<-setNames(c('#334155','#0072B2','#009E73','#D55E00','#CC79A7','#E69F00'),MODELS)
short<-setNames(c('Logistic','GPBoost spatial','GPBoost space-time','LightGBM','SVC','Random forest'),MODELS)
with_png<-function(name,fn){
  grDevices::png(file.path(PLOT_DIR,name),width=1800,height=1200,res=180)
  on.exit(grDevices::dev.off()); par(oma=c(1.5,0,0,0)); fn()
  if (MODE != 'ALL_SIX') mtext('Partial diagnostic', side=1, outer=TRUE, line=.2, cex=.65)
}
for(k in METRICS) {
  if (!any(is.finite(all_eval[[k]]))) next
  with_png(paste0(k,'_by_year.png'),function(){
    par(mar=c(5,5,4,2)); rng<-range(all_eval[[k]],finite=TRUE)
    if(diff(rng)==0) rng<-rng+c(-1,1)*max(0.001,abs(rng[1])*0.05)
    plot(YEARS,rep(NA_real_,length(YEARS)),type='n',ylim=rng,xaxt='n',xlab='Test year',ylab=k,main=paste(k,'by test year'))
    axis(1,at=YEARS); abline(v=2020,lty=2,col='grey65'); grid(nx=NA,ny=NULL,col='grey90')
    for(m in complete){d<-all_eval[all_eval$model==m,]; lines(d$pred_year,d[[k]],type='b',pch=19,lwd=2,col=cols[m])}
    legend('topright',legend=short[complete],col=cols[complete],lty=1,pch=19,cex=.75,bg='white')
  })
}
with_png('actual_vs_predicted_default_rate.png',function(){
  par(mar=c(5,5,4,2)); v<-range(c(all_eval$mean_pd,all_eval$default_rate))*100
  if(diff(v)==0) v<-v+c(-.01,.01)
  plot(YEARS,counts$default_rate*100,type='b',pch=17,lwd=3,ylim=v,xaxt='n',xlab='Test year',ylab='Default rate (%)',main='Observed vs predicted mean default rate')
  axis(1,at=YEARS); abline(v=2020,col='grey65',lty=2)
  for(m in complete){d<-all_eval[all_eval$model==m,];lines(d$pred_year,d$mean_pd*100,type='b',pch=19,col=cols[m],lwd=2)}
  legend('topright',legend=c('Observed',short[complete]),col=c('black',cols[complete]),pch=c(17,rep(19,length(complete))),lty=1,bg='white',cex=.75)
})
for(yr in YEARS) with_png(paste0('calibration_',yr,'.png'),function(){
  d<-calibration[calibration$pred_year==yr & calibration$n>0,]
  mx<-max(c(d$mean_pd,d$actual_rate),na.rm=TRUE)*100
  if(mx<=0) mx<-1
  plot(c(0,mx),c(0,mx),type='n',xlab='Mean predicted PD (%)',ylab='Observed default rate (%)',main=paste('Reliability diagram:',yr),asp=1)
  abline(0,1,lty=2,col='grey50')
  for(m in complete){a<-d[d$model==m,];lines(a$mean_pd*100,a$actual_rate*100,type='b',pch=19,col=cols[m],lwd=2)}
  legend('topleft',legend=short[complete],col=cols[complete],lty=1,pch=19,cex=.75,bg='white')
})

performance_summary <- summary[match(complete,summary$model),c('model','n_years','n_test','n_defaults',PAPER_METRICS),drop=FALSE]
performance_summary$ece_bins <- nb
performance_summary$aggregation <- 'unweighted mean of annual scores'
performance_summary$run_scope <- MODE
performance_summary$conditional_alignment <- conditional
write_csv(performance_summary,'model_performance_summary.csv')
with_png('model_performance_summary.png',function(){
  par(mar=c(1,1,1,1)); plot.new(); plot.window(xlim=c(0,1),ylim=c(0,1))
  text(.035,.94,'Individual default prediction performance',adj=0,font=2,cex=1.55)
  text(.035,.88,sprintf('Test 2017-2022 | Macro-average | %s loan-years | %s defaults',
                        format(sum(counts$n_test),big.mark=',',scientific=FALSE),
                        format(sum(counts$n_defaults),big.mark=',',scientific=FALSE)),adj=0,cex=.85)
  xx <- c(.42,.55,.68,.80,.93)
  headers <- c('ROC-AUC','H-measure','Log loss','Brier','ECE')
  rect(.025,.765,.975,.83,col='#E2E8F0',border=NA)
  text(.04,.797,'Model',adj=0,font=2,cex=.9)
  text(xx,.797,headers,font=2,cex=.85)
  for(i in seq_len(nrow(performance_summary))){
    yy <- .71-(i-1)*.085
    if(i%%2==0) rect(.025,yy-.036,.975,yy+.036,col='#F1F5F9',border=NA)
    text(.04,yy,short[performance_summary$model[i]],adj=0,cex=.9)
    for(j in seq_along(PAPER_METRICS)){
      k <- PAPER_METRICS[j]; v <- performance_summary[[k]]
      best <- if(k %in% c('auc','h_measure')) max(v) else min(v)
      win <- isTRUE(v[i]==best)
      text(xx[j],yy,sprintf('%.5f',v[i]),font=if(win) 2 else 1,
           col=if(win) '#006B57' else '#263238',cex=.87)
    }
  }
})

pooled_cal <- do.call(rbind,lapply(complete,function(m){
  yy <- unlist(lapply(ref,`[[`,'y'),use.names=FALSE)
  pp <- unlist(preds[[m]][as.character(YEARS)],use.names=FALSE)
  data.frame(model=m,calib(yy,pp))
}))
write_csv(pooled_cal,'calibration_pooled.csv')
with_png('calibration_pooled.png',function(){
  d <- pooled_cal[pooled_cal$n>0,]
  mx <- max(c(d$mean_pd,d$actual_rate))*100
  if(mx<=0) mx <- 1
  plot(c(0,mx),c(0,mx),type='n',asp=1,xlab='Mean predicted PD (%)',
       ylab='Observed default rate (%)',main='Reliability diagram: pooled 2017-2022')
  abline(0,1,lty=2,col='grey50')
  for(m in complete){a <- d[d$model==m,]; lines(a$mean_pd*100,a$actual_rate*100,type='b',pch=19,col=cols[m],lwd=2)}
  legend('topleft',legend=short[complete],col=cols[complete],lty=1,pch=19,cex=.75,bg='white')
})

pairs <- rbind(data.frame(rq='RQ1',reference='Logistic_regression',candidate=setdiff(MODELS,'Logistic_regression')),
               data.frame(rq='RQ2',reference='LightGBM',candidate='GPBoost_spatial'),
               data.frame(rq='RQ3',reference='GPBoost_spatial',candidate='GPBoost_spatio_temporal'))
pairs <- pairs[pairs$reference %in% complete & pairs$candidate %in% complete,,drop=FALSE]
deltas <- pairs
for(k in PAPER_METRICS) deltas[[paste0('delta_',k)]] <- summary[[k]][match(pairs$candidate,summary$model)]-summary[[k]][match(pairs$reference,summary$model)]
deltas$run_scope <- rep(MODE,nrow(deltas))
deltas$conditional_alignment <- rep(conditional,nrow(deltas))
write_csv(deltas,'pairwise_metric_differences.csv')

meta_cache <- new.env(parent=emptyenv())
read_meta <- function(path){
  if (!file.exists(path)) return(NULL)
  if (!exists(path,envir=meta_cache,inherits=FALSE)) {
    x <- tryCatch(readRDS(path),error=function(e){warning('Cost metadata: ',path,': ',conditionMessage(e)); NULL})
    assign(path,x,envir=meta_cache)
  }
  get(path,envir=meta_cache,inherits=FALSE)
}
scalar_num <- function(x){
  if(is.null(x)||length(x)!=1L) return(NA_real_)
  z <- suppressWarnings(as.numeric(as.character(x)))
  if(length(z)==1L&&is.finite(z)&&z>=0) z else NA_real_
}
param_row <- function(x,key,yr){
  if(!is.data.frame(x)||!key %in% names(x)) return(NULL)
  sel <- which(as.character(x[[key]])==as.character(yr))
  if(length(sel)==1L) x[sel,,drop=FALSE] else NULL
}
cost_one <- function(m,yr){
  dir <- file.path(TRAIN_DIR,m,'data')
  rec <- data.frame(model=m,pred_year=yr,n_train_reference=unname(attr(ref,'n_train_reference')[as.character(yr)]),
                    n_train_observed=NA_real_,n_features=NA_real_,train_seconds=NA_real_,predict_seconds=NA_real_,
                    tuning_seconds=NA_real_,tuning_budget=NA_character_,hardware=NA_character_,ram_gb=NA_real_,
                    time_definition=NA_character_,source=NA_character_)
  path <- file.path(dir,paste0('parameters_',m,'.rds'))
  x <- read_meta(path)
  if(m=='GPBoost_spatial'){
    a <- param_row(x,'pred_year',yr)
    if(!is.null(a)){rec$train_seconds <- 60*scalar_num(field(a,'time_training_mins'));rec$time_definition <- 'Recorded training time, minutes converted to seconds'}
  } else if(m=='GPBoost_spatio_temporal'){
    a <- param_row(x,'year',yr-1L)
    if(!is.null(a)){rec$train_seconds <- scalar_num(field(a,'time_training'));rec$time_definition <- 'gpb.train elapsed seconds; year in parameters is validation year'}
  } else if(m=='SVC'){
    a <- param_row(x,'test_year',yr)
    if(!is.null(a)){rec$train_seconds <- scalar_num(field(a,'time_training'));rec$n_train_observed <- scalar_num(field(a,'n_train'));rec$time_definition <- 'Final model training; excludes separately recorded RFF/calibration time'}
  } else if(m=='Random_Forest'){
    path <- file.path(dir,sprintf('predictions_%d.rds',yr)); a <- read_meta(path)
    if(!is.null(a)&&isTRUE(scalar_num(field(a,'prediction_year'))==yr)&&!isTRUE(field(a,'diagnostic_only'))){
      rec$train_seconds <- scalar_num(field(a,'time_training'));rec$n_train_observed <- scalar_num(field(a,'n_train'));rec$time_definition <- 'Forest fit time; not total pipeline elapsed_sec'
    }
  } else if(m=='LightGBM'){
    path <- file.path(dir,'computational_cost.csv')
    check(file.exists(path), 'Missing LightGBM cost CSV: ', path)
    a_all <- utils::read.csv(path, stringsAsFactors=FALSE)
    check(all(c('model','pred_year','train_seconds','predict_seconds','n_train_observed','n_features','hardware','ram_gb','time_definition') %in% names(a_all)), 'Invalid LightGBM cost CSV schema')
    check(nrow(a_all)==length(YEARS) && all(a_all$model=='LightGBM') && !anyDuplicated(a_all$pred_year) && setequal(a_all$pred_year,YEARS), 'LightGBM cost CSV must contain exactly six distinct test years')
    a <- param_row(a_all,'pred_year',yr)
    for(k in c('train_seconds','predict_seconds','n_train_observed','n_features','ram_gb')) rec[[k]] <- scalar_num(field(a,k))
    check(all(is.finite(c(rec$train_seconds,rec$predict_seconds,rec$n_train_observed,rec$n_features,rec$ram_gb))), 'Invalid LightGBM cost fields for ',yr)
    check(rec$n_train_observed==rec$n_train_reference, 'LightGBM cost train count mismatch for ',yr)
    rec$hardware <- as.character(a$hardware)
    rec$time_definition <- as.character(a$time_definition)
  } else if(m=='Logistic_regression'){
    
    a <- param_row(x,'pred_year',yr); if(is.null(a)) a <- param_row(x,'test_year',yr)
    if(!is.null(a)){
      rec$train_seconds <- scalar_num(field(a,c('time_training','time_training_secs','time_training_seconds','train_seconds','time_training_sec')))
      if(is.na(rec$train_seconds)) rec$train_seconds <- 60*scalar_num(field(a,'time_training_mins'))
      rec$n_train_observed <- scalar_num(field(a,'n_train'))
      if(!is.na(rec$train_seconds)) rec$time_definition <- 'Explicit training-time field in Logistic parameters; verify timing scope'
    }
  }
  if(!is.na(rec$train_seconds)||!is.na(rec$n_train_observed)) rec$source <- path
  rec
}
cost <- do.call(rbind,lapply(complete,function(m) do.call(rbind,lapply(YEARS,function(yr) cost_one(m,yr)))))
manual_path <- file.path(ROOT,'4_evaluation','experiment_costs.csv')
if(file.exists(manual_path)){
  manual <- utils::read.csv(manual_path,stringsAsFactors=FALSE,na.strings=c('','NA'))
  check(all(c('model','pred_year') %in% names(manual)), 'experiment_costs.csv requires model and pred_year')
  mk <- paste(manual$model,manual$pred_year); check(!anyDuplicated(mk),'Duplicate experiment_costs keys')
  idx <- match(paste(cost$model,cost$pred_year),mk)
  for(k in intersect(c('n_train_observed','n_features','train_seconds','predict_seconds','tuning_seconds','tuning_budget','hardware','ram_gb','time_definition','source'),names(manual))){
    v <- manual[[k]][idx]; use <- !is.na(v)&nzchar(as.character(v))
    if(k %in% c('n_train_observed','n_features','train_seconds','predict_seconds','hardware','ram_gb','time_definition','source'))
      use <- use & cost$model!='LightGBM' # prefer the newly measured LightGBM CSV
    if(is.numeric(cost[[k]])){
      v <- suppressWarnings(as.numeric(v)); check(all(is.finite(v[use])&v[use]>=0),'Invalid manual cost field: ',k)
    } else v <- as.character(v)
    cost[[k]][use] <- v[use]
  }
}
rm(list=ls(meta_cache,all.names=TRUE),envir=meta_cache)
cost$run_scope <- MODE
write_csv(cost,'computational_cost_by_year.csv')
cost_summary <- do.call(rbind,lapply(complete,function(m){
  d <- cost[cost$model==m,]; n <- sum(is.finite(d$train_seconds))
  data.frame(model=m,n_years_with_train_time=n,total_train_seconds=if(n==length(YEARS)) sum(d$train_seconds) else NA_real_,
             mean_train_seconds=if(n==length(YEARS)) mean(d$train_seconds) else NA_real_,
             hardware=if(all(!is.na(d$hardware))) paste(unique(d$hardware),collapse='; ') else NA_character_,
             timing_scope=if(all(!is.na(d$time_definition))) paste(unique(d$time_definition),collapse='; ') else NA_character_,
             auc=summary$auc[match(m,summary$model)],brier_score=summary$brier_score[match(m,summary$model)],
             interpretation='Descriptive only; compare directly only after verifying hardware, sample size and timing scope')
}))
write_csv(cost_summary,'computational_cost_summary.csv')

paper <- data.frame(model=c('Logistic_regression','GPBoost_spatial','GPBoost_spatio_temporal'),
                    test_period='2008-2022',auc=c(.7676,.7716,.7772),h_measure=c(.2024,.2065,.2149),
                    binary_logloss=c(.07926,.07816,.07944),brier_score=c(.01663,.01633,.01658),
                    exp_calib_err=c(.01128,.008993,.01066),source='Kundig and Sigrist (2026), Table 2, p.1027')
write_csv(paper,'paper_benchmark_metrics.csv')

writeLines(c(
  'Reference: https://github.com/pkuendig/SpaceTimeML/blob/main/4_evaluation/eval_predictions.R',
  paste('Scope:', MODE),
  paste('Complete models:', paste(complete, collapse=', ')),
  paste('Conditional positional alignment:', conditional),
  'Aggregation: unweighted annual mean; pooled metrics reported separately.',
  paste('ECE: shared pooled quantile bins;', nb, 'effective bins.'),
  'PR-AUC: ROCR aucpr.',
  'Portfolio loss: not evaluated.'
), file.path(OUT, 'evaluation_metadata.txt'))
writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
writeLines(c(MODE,paste('Conditional positional alignment:',conditional)),file.path(OUT,'RUN_COMPLETE.txt'))
cat('\nFINISHED: ',MODE,' | ',OUT,'\n',sep='')
print(summary,row.names=FALSE)
