rm(list=ls())
require(caret)
require(doParallel)
setwd("~/codes/M2SDS")
load("insurance.rda")
summary(insurance)
set.seed(11)
train = sample(nrow(insurance), size = 0.75*nrow(insurance), rep=FALSE)
df_app = insurance[train,]
df_test = insurance[-train,]


nb_cpus = parallel::detectCores()-2 ## nombre de cpus
cl = makePSOCKcluster(nb_cpus) ## creation du cluster
registerDoParallel(cl) ## distribution 
ctrl = trainControl(method="repeatedcv", number = 5, repeats = 10)
grille = data.frame(mtry=1:(ncol(df_app)-1))
rf_model = train(charges~., 
                 data=df_app, 
                 method="rf",
                 ntree = 1000,
                 trControl=ctrl,
                 tuneGrid=grille)
stopCluster(cl) ## fin de la parallelisation
registerDoSEQ() ## liberer l'environnement
plot(rf_model)
print(rf_model)
rf_pred = predict(rf_model, df_test)
sqrt(mean((rf_pred-df_test$charges)**2))




## gradient boosting 
nb_cpus = parallel::detectCores()-2 ## nombre de cpus
cl = makePSOCKcluster(nb_cpus) ## creation du cluster
registerDoParallel(cl) ## distribution 
ctrl = trainControl(method="repeatedcv", number = 5, repeats = 10)
grille = data.frame(expand.grid(interaction.depth = 2:10,
                                n.minobsinnode = 3*(2:9),
                                shrinkage = c(0.01, 0.05, 0.1),
                                n.trees = 5*(10:15)))
gbm_model = train(charges~., 
                  data=df_app, 
                  method="gbm",
                  distribution = "gaussian",
                  trControl=ctrl,
                  tuneGrid=grille)
stopCluster(cl) 
registerDoSEQ() 
plot(gbm_model)
print(gbm_model)
gbm_pred = predict(gbm_model, df_test)
sqrt(mean((gbm_pred-df_test$charges)**2))

