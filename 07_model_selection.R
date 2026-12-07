# MTH 420 NHL salary project: Homework 6 model expansion.
# Run from repository root. Does not overwrite existing project outputs.
# 18 original predictor terms = 20 treatment-coded columns (Pos has 3).
# Outer CV and final tuning use the original training observations in file order.
# The existing 210-player test set is used only after all tuning.
required <- c("leaps", "glmnet", "pls")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing)) stop("Install packages first: ", paste(missing, collapse=", "))
run_model_expansion <- function() {
  out <- "output/model_expansion"
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  save_csv <- function(x, file) write.csv(x, file.path(out,file), row.names=FALSE, na="")
  d <- read.csv("data/clean_stats.csv", check.names=FALSE, fileEncoding="UTF-8-BOM")
  names(d)[names(d)=="+/-"] <- "PlusMinus"
  d$Pos <- factor(d$Pos, levels=c("C","LW","RW","D"))
  d$Conference <- factor(d$Conference, levels=c("Eastern","Western"))
  d$Award <- factor(d$Award, levels=c("No","Yes"))
  d$ELC <- factor(d$ELC, levels=c("No","Yes"))
  f <- log_AAV ~ Pos + Conference + Award + ELC + Age + GP + PPG_rate + G + A +
    PlusMinus + PIM + SOG + ATOI.min + BLK + HIT + TAKE + GIVE + Length
  vars <- attr(terms(f),"term.labels")
  stopifnot(nrow(d)==698, all(complete.cases(d[,all.vars(f)])), all(d$AAV>0),
            max(abs(d$log_AAV-log(d$AAV))) < 1e-8)
  split <- read.csv("output/train_test_split.csv", fileEncoding="UTF-8-BOM")
  split <- split[order(split$Row_ID),]
  stopifnot(identical(as.integer(split$Row_ID),seq_len(nrow(d))),
            all(split$Player.name==d$Player.name), all(split$Age==d$Age),
            all(split$Set %in% c("Train","Test")))
  train <- which(split$Set=="Train"); test <- which(split$Set=="Test")
  stopifnot(length(train)==488, length(test)==210)
  mm <- model.matrix(f,d)
  x <- mm[,-1,drop=FALSE]; y <- d$log_AAV
  term_map <- setNames(vars[attr(mm,"assign")[-1]],colnames(x))
  stopifnot(ncol(x)==20, all(make.names(colnames(x))==colnames(x)))
  set.seed(420); fold_id <- sample(rep(1:10,length.out=length(train)))
  folds <- function(n) {set.seed(420); sample(rep(1:10,length.out=n))}
  methods <- c("Full OLS","AIC + VIF","Subset Cp","Subset BIC","Subset adjusted R2",
               "Forward adjusted R2","Backward adjusted R2","Ridge","Lasso","PCR","PLS")
  subset_methods <- methods[3:7]
  # Original protected, bidirectional AIC + GVIF^(1/df) selection.
  vif <- function(m) {
    a <- model.matrix(m); groups <- attr(a,"assign")[-1]; r <- cor(a[,-1,drop=FALSE]);
    terms <- attr(terms(m),"term.labels")
    z <- vapply(seq_along(terms),function(j) {
      ix <- which(groups==j); rest <- which(groups!=j)
      (det(r[ix,ix,drop=FALSE])*det(r[rest,rest,drop=FALSE])/det(r))^(1/length(ix))
    },numeric(1))
    sort(setNames(z,terms),decreasing=TRUE)
  }
  original_selection <- function(dat) {
    ff <- f; environment(ff) <- environment()
    initial <- lm(ff,data=dat)
    protected <- c("Pos","PPG_rate","ATOI.min","ELC")
    m <- step(initial,scope=list(lower=reformulate(protected),upper=ff),direction="both",trace=0)
    history <- as.data.frame(m$anova); history$Step <- as.character(history$Step)
    vhist <- data.frame(Removed=character(),Max_VIF_before=numeric(),Max_VIF_after=numeric(),AIC=numeric(),Adj_R2=numeric())
    repeat {
      v <- vif(m); if (max(v)<=10) break
      candidates <- setdiff(names(v),protected)
      high <- intersect(names(v)[v>10],candidates); if(length(high)) candidates <- high
      if(!length(candidates)) stop("Protected terms still have excessive VIF")
      alt <- lapply(candidates,function(t) lm(reformulate(setdiff(attr(terms(m),"term.labels"),t),response="log_AAV"),data=dat))
      score <- vapply(alt,function(a) max(vif(a)),numeric(1)); j <- which.min(score); m <- alt[[j]]
      vhist <- rbind(vhist,data.frame(Removed=candidates[j],Max_VIF_before=max(v),Max_VIF_after=score[j],AIC=AIC(m),Adj_R2=summary(m)$adj.r.squared))
    }
    list(model=m, aic=history, vif=vhist)
  }
  # Encode categorical columns individually, like regsubsets and glmnet.
  # A categorical term counts as retained if any of its dummy columns remains.
  predict_coef <- function(b,z) as.numeric(b[1]+z %*% b[-1])
  fit_all <- function(ids, val, inner, details=FALSE) {
    a <- x[ids,,drop=FALSE]; b <- y[ids]; z <- x[val,,drop=FALSE]
    stopifnot(all(apply(a,2,sd)>0), qr(cbind(1,a))$rank==ncol(a)+1)
    fits <- list(); paths <- list(); curves <- list(); load <- list()
    add <- function(name,coef,lambda=NA_real_,components=NA_integer_,criterion=NA_real_,xvar=NA_real_,yvar=NA_real_) {
      full <- setNames(numeric(ncol(a)+1),c("(Intercept)",colnames(a)))
      stopifnot(all(names(coef) %in% names(full)),all(is.finite(coef)))
      full[names(coef)] <- coef
      fits[[name]] <<- list(coef=full, lambda=lambda, components=components, criterion=criterion,
        xvar=xvar,yvar=yvar, pred=predict_coef(full,z), fitted=predict_coef(full,a))
    }
    dat <- d[ids,,drop=FALSE]
    add("Full OLS",coef(lm(f,data=dat)))
    orig <- original_selection(dat); add("AIC + VIF",coef(orig$model))
    # Homework 6: all subset sizes, then select with the specified criterion.
    subs <- lapply(c("exhaustive","forward","backward"),function(m)
      leaps::regsubsets(a,b,nvmax=ncol(a),method=m))
    names(subs) <- c("Best subset","Forward","Backward")
    sums <- lapply(subs,summary)
    for(i in seq_along(subset_methods)) {
      j <- c(1,1,1,2,3)[i]; metric <- c("cp","bic","adjr2","adjr2","adjr2")[i]
      v <- sums[[j]][[metric]]; k <- if(metric=="adjr2") which.max(v) else which.min(v)
      add(subset_methods[i],coef(subs[[j]],id=k),criterion=v[k])
    }
    for(j in seq_along(subs)) {
      s <- sums[[j]]
      curves[[j]] <- data.frame(Family=names(subs)[j],Size=seq_along(s$cp),Cp=s$cp,BIC=s$bic,Adj_R2=s$adjr2)
    }
    for(name in c("Ridge","Lasso")) {
      alpha <- if(name=="Ridge") 0 else 1
      cv <- glmnet::cv.glmnet(a,b,alpha=alpha,foldid=inner,standardize=TRUE,type.measure="mse")
      cc <- as.matrix(coef(cv,s="lambda.min")); add(name,setNames(cc[,1],rownames(cc)),lambda=cv$lambda.min)
      if(details) {
        # Standardized slopes: original-scale coefficients multiplied by training SD.
        mat <- as.matrix(cv$glmnet.fit$beta)*apply(a,2,sd)
        paths[[name]] <- data.frame(Model=name,Term=rep(rownames(mat),times=ncol(mat)),Lambda=rep(cv$glmnet.fit$lambda,each=nrow(mat)),Coefficient=as.vector(mat))
        curves[[name]] <- data.frame(Model=name,Lambda=cv$lambda,MSE=cv$cvm,SE=cv$cvsd,Selected=cv$lambda==cv$lambda.min)
      }
    }
    seg <- split(seq_len(nrow(a)),inner) # explicit common inner validation segments
    comp_dat <- data.frame(response=b,a,check.names=FALSE)
    for(name in c("PCR","PLS")) {
      fun <- if(name=="PCR") pls::pcr else pls::plsr
      m <- fun(response~.,data=comp_dat,ncomp=ncol(a),scale=TRUE,validation="CV",segments=seg)
      mse <- as.numeric(pls::MSEP(m,estimate="CV")$val[1,1,]) # intercept-only then 1:p
      k <- which.min(mse[-1]) # select at least one component
      # Recover raw-column slopes from predictions at 0 and each unit vector.
      basis <- rbind(rep(0,ncol(a)),diag(ncol(a))); colnames(basis) <- colnames(a)
      pp <- as.numeric(predict(m,newdata=as.data.frame(basis),ncomp=k))
      cc <- setNames(c(pp[1],pp[-1]-pp[1]),c("(Intercept)",colnames(a)))
      xv <- sum(pls::explvar(m)[seq_len(k)])
      yv <- 100*(1-mean((b-predict_coef(cc,a))^2)/mean((b-mean(b))^2))
      add(name,cc,components=k,xvar=xv,yvar=yv)
      if(details) {
        curves[[name]] <- data.frame(Model=name,Components=0:(length(mse)-1),MSEP=mse,Selected=0:(length(mse)-1)==k,
                                      Cumulative_X_variance=c(0,cumsum(pls::explvar(m))))
        w <- if(name=="PCR") m$loadings else m$loading.weights
        w <- as.matrix(w)[,seq_len(k),drop=FALSE]
        load[[name]] <- data.frame(Model=name,Term=rep(rownames(w),times=k),Component=rep(seq_len(k),each=nrow(w)),Weight=as.vector(w))
      }
    }
    list(fits=fits,curves=curves,paths=paths,load=load,original=orig)
  }
  # All selection is rerun on each outer training set; outer fold predictions
  # never participate in tuning. Same outer/inner folds for every strategy.
  oof <- matrix(NA_real_,length(train),length(methods),dimnames=list(NULL,methods))
  inner_records <- list(); outer_details <- list()
  for(k in 1:10) {
    cat("Outer fold",k,"of 10\n")
    ix <- which(fold_id!=k); iv <- which(fold_id==k); inner <- folds(length(ix))
    inner_records[[k]] <- data.frame(Outer_fold=k,Row_ID=train[ix],Inner_fold=inner)
    fit <- fit_all(train[ix],train[iv],inner)
    for(name in methods) oof[iv,name] <- fit$fits[[name]]$pred
    outer_details[[k]] <- do.call(rbind,lapply(methods,function(name) {
      g <- fit$fits[[name]]
      data.frame(Outer_fold=k,Model=name, MSE=mean((y[train[iv]]-g$pred)^2),Lambda=g$lambda,Components=g$components,
        Selected_columns=paste(names(g$coef)[-1][abs(g$coef[-1])>1e-10],collapse="; "))
    }))
  }
  stopifnot(all(is.finite(oof)))
  cv_mse <- colMeans((oof-y[train])^2)
  # Final fit on all 488 development players, same outer folds for tuning.
  cat("Final training fits\n")
  final <- fit_all(train,test,fold_id,details=TRUE)
  coefs <- do.call(rbind,lapply(methods,function(name) {
    g <- final$fits[[name]]; cc <- g$coef[-1]
    data.frame(Model=name,Column=names(g$coef),Term=c("Intercept",unname(term_map[names(cc)])),Coefficient=unname(g$coef),
               Standardized_slope=c(NA_real_,unname(cc*apply(x[train,,drop=FALSE],2,sd))),Nonzero=abs(g$coef)>1e-10)
  }))
  results <- do.call(rbind,lapply(methods,function(name) {
    g <- final$fits[[name]]; nz <- names(g$coef)[-1][abs(g$coef[-1])>1e-10]
    smear <- mean(exp(y[train]-g$fitted)); pred <- exp(g$pred)*smear
    component_model <- name %in% c("PCR","PLS")
    data.frame(Model=name,CV_MSE_log=unname(cv_mse[name]),CV_RMSE_log=sqrt(cv_mse[name]),
      Test_MSE_log=mean((y[test]-g$pred)^2),Test_RMSE_log=sqrt(mean((y[test]-g$pred)^2)),
      Test_R2_log=1-sum((y[test]-g$pred)^2)/sum((y[test]-mean(y[test]))^2),
      Test_RMSE_dollars=sqrt(mean((d$AAV[test]-pred)^2)),Test_MAE_dollars=mean(abs(d$AAV[test]-pred)),
      Nonzero_columns=if(component_model) NA_integer_ else length(nz),
      Retained_terms=if(component_model) NA_integer_ else length(unique(term_map[nz])),
      Selected_terms=if(component_model) "All inputs combined into components" else paste(unique(term_map[nz]),collapse="; "),
      Lambda=g$lambda,Components=g$components,Criterion_value=g$criterion,
      X_variance_pct=g$xvar,Y_variance_pct=g$yvar,Smearing_factor=smear,row.names=NULL)
  }))
  results <- results[order(results$CV_MSE_log),]; results$CV_rank <- seq_len(nrow(results))
  pred <- do.call(rbind,lapply(methods,function(name) {
    g <- final$fits[[name]]; sm <- mean(exp(y[train]-g$fitted))
    data.frame(Model=name,Row_ID=test,Player=d$Player.name[test],Actual_AAV=d$AAV[test],Predicted_AAV=exp(g$pred)*sm,Actual_log=y[test],Predicted_log=g$pred)
  }))
  retention <- do.call(rbind,lapply(c("Full OLS","AIC + VIF",subset_methods,"Lasso"),function(name) {
    c <- coefs[coefs$Model==name & coefs$Column!="(Intercept)",]
    data.frame(Model=name,Term=vars,Retained=vapply(vars,function(v) any(c$Nonzero[c$Term==v]),logical(1)))
  }))
  save_csv(results,"model_comparison.csv"); save_csv(coefs,"coefficients.csv"); save_csv(retention,"variable_retention.csv")
  save_csv(pred,"test_predictions.csv"); save_csv(data.frame(Row_ID=train,Actual_log=y[train],Outer_fold=fold_id,oof,check.names=FALSE),"outer_predictions.csv")
  save_csv(do.call(rbind,inner_records),"inner_folds.csv"); save_csv(do.call(rbind,outer_details),"outer_fold_results.csv")
  save_csv(do.call(rbind,final$curves[1:3]),"subset_criteria.csv")
  save_csv(do.call(rbind,final$paths),"shrinkage_paths.csv")
  save_csv(do.call(rbind,final$curves[c("Ridge","Lasso")]),"shrinkage_cv.csv")
  save_csv(do.call(rbind,final$curves[c("PCR","PLS")]),"component_cv.csv")
  save_csv(do.call(rbind,final$load),"component_loadings.csv")
  save_csv(final$original$aic,"original_training_aic_history.csv"); save_csv(final$original$vif,"original_training_vif_history.csv")
  # Reconstruct full-data history for the old inference model only; not evaluated.
  orig_all <- original_selection(d)
  save_csv(orig_all$aic,"original_inference_aic_history.csv"); save_csv(orig_all$vif,"original_inference_vif_history.csv")
  save_csv(data.frame(Term=attr(terms(orig_all$model),"term.labels")),"original_inference_selected_terms.csv")
  # Check that the replicated existing baseline matches the archived held-out result.
  old <- read.csv("output/validation_results.csv")
  new <- results[results$Model=="AIC + VIF",]
  if(abs(old$Test_R2-new$Test_R2_log)>1e-7 || abs(old$Test_RMSE_dollars-new$Test_RMSE_dollars)>1) warning("Existing AIC+VIF baseline did not reproduce saved results; investigate before presenting.")
  capture.output(sessionInfo(),file=file.path(out,"session_info.txt"))
  print(results[,c("Model","CV_MSE_log","Test_R2_log","Test_RMSE_dollars","Retained_terms","Components","Lambda")],row.names=FALSE)
  invisible(results)
}
run_model_expansion()
