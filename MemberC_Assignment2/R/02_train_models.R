# Member C ONLY: Random Forest 5-fold CV; no other models are trained.
source("R/01_modeling_prep.R")
library(ranger)
grid <- expand.grid(num.trees=c(150,300),mtry_rule=c("sqrt","half"),
                    min.node.size=c(2,5), stringsAsFactors=FALSE)
grid$mean_cv_macro_f1 <- NA_real_
grid$sd_cv_macro_f1 <- NA_real_
fold_scores <- list()
mtry_for <- function(rule,p) if (rule=="sqrt") max(1,floor(sqrt(p))) else max(1,floor(p/2))
fit_rf <- function(x,y,trees,mtry_rule,node,seed) {
  ranger(x=x,y=y,probability=TRUE,num.trees=trees,
    mtry=mtry_for(mtry_rule,ncol(x)),min.node.size=node,
    importance="impurity",seed=seed,num.threads=1)
}
rf_predict <- function(model,x) {
  prob <- predict(model,data=x)$predictions[,classes,drop=FALSE]
  list(pred=classes[max.col(prob,ties.method="first")],prob=prob)
}
for (i in seq_len(nrow(grid))) {
  score <- numeric(5)
  for (k in 1:5) {
    a <- train[fold!=k,]; b <- train[fold==k,]
    schema <- fit_schema(a)
    xa <- encode(a,schema); xb <- encode(b,schema)
    fit <- fit_rf(xa,a$target,grid$num.trees[i],grid$mtry_rule[i],
                  grid$min.node.size[i],SEED+k)
    pred <- rf_predict(fit,xb)$pred
    score[k] <- mean(metrics(b$target,pred)$f1)
  }
  fold_scores[[i]] <- score
  grid$mean_cv_macro_f1[i] <- mean(score)
  grid$sd_cv_macro_f1[i] <- sd(score)
}
grid <- grid[order(-grid$mean_cv_macro_f1,grid$num.trees,grid$min.node.size),]
print(grid)
write.csv(grid,"results_r/rf_cv_results.csv",row.names=FALSE)
best <- grid[1,]
schema <- fit_schema(train)
xtrain <- encode(train,schema); xtest <- encode(test,schema)
rf <- fit_rf(xtrain,train$target,best$num.trees,best$mtry_rule,best$min.node.size,SEED)
# Save only Member C's fitted Random Forest and preprocessing schema.
saveRDS(list(model=rf,schema=schema,classes=classes),
        "models_r/random_forest.rds")
prediction <- rf_predict(rf,xtest)
rf_predictions <- data.frame(record_id=test$record_id,
   actual=as.character(test$target),model="Random Forest",
   predicted=prediction$pred)
rf_predictions <- cbind(rf_predictions,as.data.frame(prediction$prob))
write.csv(rf_predictions,"results_r/rf_test_predictions.csv",row.names=FALSE)
print(best)
# Feature importance grouped by original feature from the encoded inputs.
imp <- ranger::importance(rf)
groups <- ifelse(names(imp)=="rating","rating",ifelse(grepl("^condition",names(imp)),"condition","effectiveness"))
fi <- aggregate(as.numeric(imp),list(feature=groups),sum)
names(fi)[2] <- "importance"
write.csv(fi,"results_r/rf_feature_importance.csv",row.names=FALSE)
png("results_r/rf_importance.png",width=1000,height=600,res=130)
barplot(fi$importance,names.arg=fi$feature,col="steelblue",main="Random Forest importance",ylab="Grouped impurity importance")
dev.off()
