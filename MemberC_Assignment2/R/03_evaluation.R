# Member C: evaluate all four models on the identical untouched test set.
source("R/01_modeling_prep.R")
pred <- read.csv("results_r/rf_test_predictions.csv", stringsAsFactors=FALSE)
stopifnot(all(pred$model=="Random Forest"))
# Evaluate team predictions ONLY after Members A and B supply them.
# No model training is performed in this evaluation script.
expected <- c("Logistic Regression","Decision Tree","Random Forest","Naive Bayes")
team_models <- setdiff(expected,"Random Forest")
if (file.exists("results_r/teammate_predictions.csv")) {
  team <- read.csv("results_r/teammate_predictions.csv",stringsAsFactors=FALSE)
  stopifnot(all(names(pred) %in% names(team)),
            all(team$model %in% team_models))
  pred <- rbind(pred,team[,names(pred)])
}
missing_models <- setdiff(expected,unique(pred$model))
if (length(missing_models)>0) {
  message("Pending teammate predictions: ",paste(missing_models,collapse=", "))
}
summary <- list(); per_class <- list(); confusion <- list()
for (nm in unique(pred$model)) {
  p <- pred[pred$model==nm,]
  stopifnot(!anyDuplicated(p$record_id),setequal(p$record_id,test$record_id))
  p <- p[match(test$record_id,p$record_id),]
  stopifnot(all(p$actual==as.character(test$target)),
            all(p$predicted %in% classes),
            all(is.finite(as.matrix(p[,classes]))),
            all(abs(rowSums(p[,classes])-1)<1e-5),
            all(as.matrix(p[,classes])>=0))
  cm <- table(Actual=factor(p$actual,levels=classes),
              Predicted=factor(p$predicted,levels=classes))
  print(nm); print(cm)
  m <- metrics(p$actual,p$predicted)
  # Rank-based one-vs-rest ROC AUC, with average ranks for ties.
  auc <- sapply(classes,function(cl){
    actual <- p$actual==cl; rank_score <- rank(p[[cl]],ties.method="average")
    n1 <- sum(actual); n0 <- sum(!actual)
    (sum(rank_score[actual])-n1*(n1+1)/2)/(n1*n0)
  })
  summary[[nm]] <- data.frame(model=nm,accuracy=sum(diag(cm))/sum(cm),
    macro_precision=mean(m$precision),macro_recall=mean(m$recall),
    macro_specificity=mean(m$specificity),macro_f1=mean(m$f1),
    severe_recall=m$recall[3],severe_precision=m$precision[3],
    severe_f1=m$f1[3],macro_ovr_auc=mean(auc))
  m$model <- nm; per_class[[nm]] <- m
  confusion[[nm]] <- cm
  write.csv(as.data.frame.matrix(cm),file.path("results_r",paste0("cm_",gsub(" ","_",tolower(nm)),".csv")))
}
# Report only models for which actual predictions have been received.
# A full comparison is ready only if no models are pending.
out <- do.call(rbind,summary); rownames(out)<-NULL
print(out); write.csv(out,"results_r/model_metrics.csv",row.names=FALSE)
write.csv(do.call(rbind,per_class),"results_r/class_metrics.csv",row.names=FALSE)
write.csv(data.frame(model=expected,status=ifelse(expected %in% names(summary),"Evaluated","Pending teammate predictions")), "results_r/model_status.csv",row.names=FALSE)
png("results_r/model_comparison.png",width=1300,height=750,res=130)
barplot(t(as.matrix(out[,c("accuracy","macro_f1","severe_recall")])),
        names.arg=out$model,beside=TRUE,ylim=c(0,1),
        legend.text=c("Accuracy","Macro F1","Severe recall"),
        args.legend=list(x="topright",cex=.8),col=c("steelblue","darkorange","seagreen"),
        ylab="Score",main="Holdout model comparison")
dev.off()
png("results_r/confusion_matrices.png",width=1200,height=1000,res=130)
par(mfrow=if(length(confusion)==1)c(1,1) else c(2,2),mar=c(5,5,3,1))
for (nm in names(confusion)) {
  cm <- confusion[[nm]]
  image(1:3,1:3,t(cm[3:1,]),axes=FALSE,col=hcl.colors(15,"Blues",rev=TRUE),
        xlab="Predicted",ylab="Actual",main=nm)
  axis(1,1:3,c("No","Mild/mod.","Severe/ext."));axis(2,1:3,rev(c("No","Mild/mod.","Severe/ext.")),las=2)
  for (i in 1:3) for (j in 1:3) text(j,4-i,cm[i,j])
}
dev.off()
capture.output(sessionInfo(),file="results_r/sessionInfo.txt")
