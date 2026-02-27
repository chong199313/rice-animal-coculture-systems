# @ Written by Chong Wang

#1: Meta-analysis #############################################################

##1.1.1：yield_coculture models ######
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='yield_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
               m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$system)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='rice-chicken',desc := 'rice-chicken']
d02.treat[treatment=='rice-crab',desc := 'rice-crab']
d02.treat[treatment=='rice-crayfish',desc := 'rice-crayfish']
d02.treat[treatment=='rice-duck',desc := 'rice-duck']
d02.treat[treatment=='rice-fish',desc := 'rice-fish']
d02.treat[treatment=='rice-frog',desc := 'rice-frog']
d02.treat[treatment=='rice-loach',desc := 'rice-loach']
d02.treat[treatment=='rice-turtle',desc := 'rice-turtle']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[system==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.1.2：yield_growing period categories######
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='yield_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
               m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$growing)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='early',desc := 'early rice']
d02.treat[treatment=='late',desc := 'late rice']
d02.treat[treatment=='single',desc := 'single rice']
d02.treat[treatment=='ratoon',desc := 'ratoon rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[growing==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),   
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.1.3：yield_subspecies#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='yield_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
               m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$subspecies)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='indica',desc := 'indica rice']
d02.treat[treatment=='japonica',desc := 'japonica rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[subspecies==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),         
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),    
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.2.1：N2O_coculture models#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='N2O_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = N2Ot_mean, sd1i = N2Ot_sd, n1i = replication,
               m2i = N2Oc_mean, sd2i = N2Oc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$system)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='rice-crab',desc := 'rice-crab']
d02.treat[treatment=='rice-crayfish',desc := 'rice-crayfish']
d02.treat[treatment=='rice-duck',desc := 'rice-duck']
d02.treat[treatment=='rice-fish',desc := 'rice-fish']
d02.treat[treatment=='rice-frog',desc := 'rice-frog']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[system==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.2.2：N2O_growing period categories#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='N2O_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = N2Ot_mean, sd1i = N2Ot_sd, n1i = replication,
               m2i = N2Oc_mean, sd2i = N2Oc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$growing)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='early',desc := 'early rice']
d02.treat[treatment=='late',desc := 'late rice']
d02.treat[treatment=='single',desc := 'single rice']
d02.treat[treatment=='ratoon',desc := 'ratoon rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[growing==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),   
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.2.3：N2O_subspecies#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='N2O_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = N2Ot_mean, sd1i = N2Ot_sd, n1i = replication,
               m2i = N2Oc_mean, sd2i = N2Oc_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$subspecies)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='indica',desc := 'indica rice']
d02.treat[treatment=='japonica',desc := 'japonica rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[subspecies==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.3.1：CH4_coculture models#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='CH4_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = CH4t_mean, sd1i = CH4t_sd, n1i = replication,
               m2i = CH4c_mean, sd2i = CH4c_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$system)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='rice-crab',desc := 'rice-crab']
d02.treat[treatment=='rice-crayfish',desc := 'rice-crayfish']
d02.treat[treatment=='rice-duck',desc := 'rice-duck']
d02.treat[treatment=='rice-fish',desc := 'rice-fish']
d02.treat[treatment=='rice-frog',desc := 'rice-frog']
d02.treat[treatment=='rice-loach',desc := 'rice-loach']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i)
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[system==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),    
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.3.2：CH4_growing period categories#####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='CH4_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = CH4t_mean, sd1i = CH4t_sd, n1i = replication,
               m2i = CH4c_mean, sd2i = CH4c_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$growing)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='early',desc := 'early rice']
d02.treat[treatment=='late',desc := 'late rice']
d02.treat[treatment=='single',desc := 'single rice']
d02.treat[treatment=='ratoon',desc := 'ratoon rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i) 
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[growing==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),    
    se = as.numeric(r_meta$se),         
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),   
    ci.ub = as.numeric(r_meta$ci.ub),   
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



##1.3.3：CH4_subspecies####
d1 <- readxl::read_xlsx('C:/Users/17371/Desktop/ricecoculture_R5.xlsx', sheet='CH4_meta')
d1 <- as.data.table(d1)
d2 <- d1
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = CH4t_mean, sd1i = CH4t_sd, n1i = replication,
               m2i = CH4c_mean, sd2i = CH4c_sd, n2i = replication )
d02 <- as.data.table(es21)
d02.treat <- data.table(treatment =  c('ALL', unique(d02$subspecies)))
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='indica',desc := 'indica rice']
d02.treat[treatment=='japonica',desc := 'japonica rice']
out2 = out3 = list()
for (i in d02.treat$treatment){
  print(i)
  if (i=='ALL'){
    print(i)
    r_meta <- rma.mv(yi,vi, data=d02, random=list(~ 1|studyid), method="REML",sparse = TRUE)
  } else {
    r_meta <- rma.mv(yi,vi, data=d02[subspecies==i, ],random= list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  out2[[i]] <- data.table(
    estimate = as.numeric(r_meta$b),     
    se = as.numeric(r_meta$se),          
    pval = round(as.numeric(r_meta$pval), 4),
    ci.lb = as.numeric(r_meta$ci.lb),    
    ci.ub = as.numeric(r_meta$ci.ub),    
    label = paste0(d02.treat[treatment==i, desc], ' (n=', r_meta$k, ')')
  )
}



#2: Random Forest #############################################################

##2.1： yield #####
d2 <- read_excel("ricecoculture_R5.xlsx", sheet="yield_RF")
dat <- d2
data <- dat %>% rename ("Precipitation"=map, "Temperature"=mat, "Aridity"=aridity, "Clay"=clay, 
                        "TN"=tn, "SOC"=soc, "pH"=ph, "BD"=bd, "Nrate"=n_dose, "Type"=type)
data.train <- sample(nrow(data),8/10*nrow(data))
train <- data[data.train,]
test<-data[-data.train,]
check_conv <- randomForest(as.formula(paste0("yield~", paste(moderators, collapse = "+"))),
                           data = train,
                           whichweights = "random",
                           num.trees = 500)
X <- dplyr::select(train, all_of(moderators)) 
mf_cv <- train(y = train$yield,
               x = X,
               method = "rf",
               keep.inbag = TRUE,
               num.threads = 6,
               verbose=TRUE,
               num.trees = 500)
mf_cv$results[which.min(mf_cv$results$RMSE), ] 
importance.export.rel <- varImp(mf_cv)$importance  
fit.forest <- mf_cv



##2.2： N2O #####
d2 <- read_excel("ricecoculture_R5.xlsx", sheet="N2O_RF")
dat <- d2
data <- dat %>% rename ("Precipitation"=map, "Temperature"=mat, "Aridity"=aridity, "Clay"=clay, 
                        "TN"=tn, "SOC"=soc, "pH"=ph, "BD"=bd, "Nrate"=n_dose, "Type"=type)
data.train <- sample(nrow(data),8/10*nrow(data))
train <- data[data.train,]
test<-data[-data.train,]
check_conv <- randomForest(as.formula(paste0("N2O~", paste(moderators, collapse = "+"))),
                           data = train,
                           whichweights = "random",
                           num.trees = 500)
X <- dplyr::select(train, all_of(moderators)) 
mf_cv <- train(y = train$N2O,
               x = X,
               method = "rf",
               keep.inbag = TRUE,
               num.threads = 6,
               verbose=TRUE,
               num.trees = 500)
mf_cv$results[which.min(mf_cv$results$RMSE), ] 
importance.export.rel <- varImp(mf_cv)$importance  
fit.forest <- mf_cv



##2.3： CH4 #####
d2 <- read_excel("ricecoculture_R5.xlsx", sheet="CH4_RF")
dat <- d2
data <- dat %>% rename ("Precipitation"=map, "Temperature"=mat, "Aridity"=aridity, "Clay"=clay, 
                        "TN"=tn, "SOC"=soc, "pH"=ph, "BD"=bd, "Nrate"=n_dose, "Type"=type)
data.train <- sample(nrow(data),8/10*nrow(data))
train <- data[data.train,]
test<-data[-data.train,]
check_conv <- randomForest(as.formula(paste0("CH4~", paste(moderators, collapse = "+"))),
                           data = train,
                           whichweights = "random",
                           num.trees = 500)
X <- dplyr::select(train, all_of(moderators)) 
mf_cv <- train(y = train$CH4,
               x = X,
               method = "rf",
               keep.inbag = TRUE,
               num.threads = 6,
               verbose=TRUE,
               num.trees = 500)
mf_cv$results[which.min(mf_cv$results$RMSE), ] 
importance.export.rel <- varImp(mf_cv)$importance  
fit.forest <- mf_cv
