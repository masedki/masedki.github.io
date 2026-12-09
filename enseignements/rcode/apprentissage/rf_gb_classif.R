rm(list=ls())
require(caret)
require(MASS)
require(doParallel)
data("Pima.te")
data("Pima.tr")
Pima_all = rbind.data.frame(Pima.tr, Pima.te)
set.seed(11)
train = sample(nrow(Pima_all), size = 0.75*nrow(Pima_all), rep=FALSE)
Pima_app = Pima_all[train,]
Pima_test = Pima_all[-train,]


reg_logistique = glm(type~., data=Pima_app, family = "binomial")
summary(reg_logistique)

pred_logistique = predict(reg_logistique, Pima_test, type="response")
pred_class_logistique = factor(ifelse(pred_logistique>=0.5, "Yes", "No"))
mean(pred_class_logistique!=Pima_test$type)


nb_cpus = parallel::detectCores()-2 ## nombre de cpus
cl = makePSOCKcluster(nb_cpus) ## creation du cluster
registerDoParallel(cl) ## distribution 
ctrl = trainControl(method="repeatedcv", number = 5, repeats = 50)
grille = data.frame(mtry=1:(ncol(Pima_app)-1))

rf_model = train(type~., 
                 data=Pima_app, 
                 method="rf",
                 ntree = 1000,
                 trControl=ctrl,
                 tuneGrid=grille)
stopCluster(cl) ## fin de la parallelisation
registerDoSEQ() ## liberer l'environnement
plot(rf_model)
print(rf_model)
rf_pred = predict(rf_model, Pima_test, type="raw")
mean(rf_pred!=Pima_test$type)


## gradient boosting 
nb_cpus = parallel::detectCores()-2 ## nombre de cpus
cl = makePSOCKcluster(nb_cpus) ## creation du cluster
registerDoParallel(cl) ## distribution 
ctrl = trainControl(method="repeatedcv", number = 5, repeats = 10)
grille = data.frame(expand.grid(interaction.depth = 2:6,
                                n.minobsinnode = 3*(2:9),
                                shrinkage = c(0.01, 0.05, 0.1),
                                n.trees = 5*(10:15)))

gbm_model = train(type~., 
                 data=Pima_app, 
                 method="gbm",
                 distribution = "adaboost",
                 trControl=ctrl,
                 tuneGrid=grille)
stopCluster(cl) ## fin de la parallelisation
registerDoSEQ() ## liberer l'environnement
plot(gbm_model)
print(gbm_model)
gbm_pred = predict(gbm_model, Pima_test, type="raw")
mean(gbm_pred!=Pima_test$type)

