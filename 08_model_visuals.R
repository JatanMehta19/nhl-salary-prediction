# Run after 07_model_selection.R from the repository root.
# Figures use computed R outputs only, never placeholder values.
if (!requireNamespace("ggplot2",quietly=TRUE)) stop("Install ggplot2 first")
library(ggplot2)
local({
  out <- "output/model_expansion"; fig <- "figures/model_expansion"
  dir.create(fig,recursive=TRUE,showWarnings=FALSE)
  read <- function(f) read.csv(file.path(out,f),check.names=FALSE)
  save <- function(p,f,w=9,h=5) ggsave(file.path(fig,f),p,width=w,height=h,dpi=300,bg="white")
  th <- theme_minimal(base_size=12)+theme(plot.title=element_text(face="bold"),panel.grid.minor=element_blank(),legend.position="bottom",plot.subtitle=element_text(color="grey35"))
  r <- read("model_comparison.csv"); winner <- r$Model[which.min(r$CV_MSE_log)]
  r$Model <- factor(r$Model,levels=rev(r$Model)); r$Best <- r$Model==winner
  p <- ggplot(r,aes(CV_MSE_log,Model,fill=Best))+geom_col(width=.72)+
    geom_text(aes(label=sprintf("%.4f",CV_MSE_log)),hjust=-.15,size=3.5)+
    scale_fill_manual(values=c("FALSE"="#7396B4","TRUE"="#0072B2"),guide="none")+
    scale_x_continuous(expand=expansion(mult=c(0,.18)))+th+
    labs(title="Which regression strategy predicts log salary best?",subtitle="Shared nested 10-fold CV on 488 training skaters; lower MSE is better",x="Outer cross-validated MSE (log AAV squared)",y=NULL)
  save(p,"01_nested_cv_comparison.png",9,6)
  p <- ggplot(r,aes(Test_RMSE_dollars/1e6,Model,fill=Best))+geom_col(width=.72)+
    geom_text(aes(label=sprintf("$%.2fM",Test_RMSE_dollars/1e6)),hjust=-.12,size=3.5)+
    scale_fill_manual(values=c("FALSE"="#7396B4","TRUE"="#0072B2"),guide="none")+
    scale_x_continuous(expand=expansion(mult=c(0,.2)))+th+
    labs(title="Held-out salary prediction errors",subtitle="Same 210 test players; blue highlights the model selected by training CV",x="Test RMSE (millions of dollars; lower is better)",y=NULL)
  save(p,"02_test_rmse_comparison.png",9,6)
  s <- read("subset_criteria.csv"); best <- s[s$Family=="Best subset",]
  long <- rbind(data.frame(Size=best$Size,Criterion="Mallows' Cp (min)",Value=best$Cp,Chosen=best$Size==best$Size[which.min(best$Cp)]),
    data.frame(Size=best$Size,Criterion="BIC (min)",Value=best$BIC,Chosen=best$Size==best$Size[which.min(best$BIC)]),
    data.frame(Size=best$Size,Criterion="Adjusted R-squared (max)",Value=best$Adj_R2,Chosen=best$Size==best$Size[which.max(best$Adj_R2)]))
  p <- ggplot(long,aes(Size,Value))+geom_line(color="#7396B4")+geom_point(size=1.6,color="#7396B4")+
    geom_point(data=long[long$Chosen,],color="#D55E00",size=3.4)+facet_wrap(~Criterion,scales="free_y")+
    scale_x_continuous(breaks=c(1,5,10,15,20))+th+labs(title="Best subset: three ways to choose model size",subtitle="Orange marks each optimum; final training fits",x="Number of encoded predictor columns",y="Selection criterion")
  save(p,"03_best_subset_criteria.png",11,4.5)
  opt <- do.call(rbind,lapply(split(s,s$Family),function(z) z[which.max(z$Adj_R2),]))
  p <- ggplot(s,aes(Size,Adj_R2,color=Family))+geom_line(linewidth=.8)+geom_point(data=opt,size=3)+th+
    labs(title="Exhaustive versus forward and backward search",subtitle="Dots mark the largest adjusted R-squared for each search",x="Number of encoded predictor columns",y="Training adjusted R-squared",color=NULL)
  save(p,"04_stepwise_comparison.png",9,5)
  path <- read("shrinkage_paths.csv"); cv <- read("shrinkage_cv.csv"); chosen <- cv[cv$Selected,]
  p <- ggplot(path,aes(log(Lambda),Coefficient,color=Term))+geom_hline(yintercept=0,color="grey75")+geom_line(linewidth=.7)+
    geom_vline(data=chosen,aes(xintercept=log(Lambda)),inherit.aes=FALSE,linetype="dashed")+facet_wrap(~Model,scales="free_x")+th+
    theme(legend.key.width=grid::unit(.45,"cm"),legend.text=element_text(size=8))+
    labs(title="Ridge shrinks; lasso can eliminate",subtitle="Dashed line = selected lambda; slopes per training SD of each encoded column",x="log(lambda)",y="Standardized slope (log AAV)",color="Predictor column")
  save(p,"05_shrinkage_paths.png",11,6.5)
  p <- ggplot(cv,aes(log(Lambda),MSE))+geom_ribbon(aes(ymin=pmax(0,MSE-SE),ymax=MSE+SE),fill="#7396B4",alpha=.25)+
    geom_line(color="#0072B2",linewidth=.8)+geom_point(data=chosen,color="#D55E00",size=3)+facet_wrap(~Model,scales="free_x")+th+
    labs(title="Selecting the regularization penalty",subtitle="Final training 10-fold tuning curves; orange = minimum MSE; band = +/- 1 SE",x="log(lambda)",y="Validation MSE (log AAV squared)")
  save(p,"06_shrinkage_tuning.png",10,4.8)
  comp <- read("component_cv.csv")
  p <- ggplot(comp,aes(Components,MSEP,color=Model))+geom_line(linewidth=.8)+geom_point(data=comp[comp$Selected,],size=3)+th+
    labs(title="PCR and PLS: choosing component count",subtitle="Points mark minimum validation MSEP among models with at least one component",x="Number of components",y="Validation MSEP (log AAV squared)",color=NULL)
  save(p,"07_component_tuning.png",9,5)
  p <- ggplot(comp,aes(Components,Cumulative_X_variance,color=Model))+geom_line(linewidth=.8)+geom_point(data=comp[comp$Selected,],size=3)+th+
    labs(title="How much predictor variation do components preserve?",subtitle="Dots mark the CV-selected component counts; this is predictor, not salary, variance",x="Number of components",y="Cumulative predictor variance explained (%)",color=NULL)
  save(p,"08_component_variance.png",9,5)
  ret <- read("variable_retention.csv"); ret$Model <- factor(ret$Model,levels=unique(ret$Model)); ret$Term <- factor(ret$Term,levels=rev(unique(ret$Term)))
  p <- ggplot(ret,aes(Model,Term,fill=Retained))+geom_tile(color="white",linewidth=.5)+
    scale_fill_manual(values=c("TRUE"="#0072B2","FALSE"="#E5E7EB"),labels=c("Removed","Retained"))+th+
    theme(axis.text.x=element_text(angle=35,hjust=1),panel.grid=element_blank())+
    labs(title="Which predictors survive variable selection?",subtitle="A categorical term is retained when at least one dummy coefficient is nonzero",x=NULL,y=NULL,fill=NULL)
  save(p,"09_variable_retention.png",10,7)
  cc <- read("coefficients.csv"); cc <- cc[cc$Model %in% c("Full OLS","AIC + VIF","Lasso","Subset BIC") & cc$Column!="(Intercept)",]
  p <- ggplot(cc,aes(Standardized_slope,Column,color=Model))+geom_vline(xintercept=0,color="grey70")+
    geom_point(position=position_dodge(width=.6),size=2)+th+
    labs(title="How selection changes estimated predictor effects",subtitle="Log-salary slope per training SD; omitted columns shown as zero",x="Standardized slope (not a significance test)",y=NULL,color=NULL)
  save(p,"10_coefficient_comparison.png",10,7)
  pred <- read("test_predictions.csv"); pred$Model <- factor(pred$Model,levels=rev(levels(r$Model)))
  p <- ggplot(pred,aes(Predicted_AAV/1e6,Actual_AAV/1e6))+geom_abline(slope=1,intercept=0,linetype="dashed",color="grey45")+
    geom_point(alpha=.45,size=.95,color="#0072B2")+facet_wrap(~Model,ncol=3)+coord_equal()+th+
    labs(title="Predicted versus actual salaries for every model",subtitle="Same 210 test players; closer to diagonal is better",x="Predicted AAV ($ millions)",y="Actual AAV ($ millions)")
  save(p,"11_predicted_vs_actual.png",12,13)
  cat("Saved 11 figures to",fig,"\n")
})
