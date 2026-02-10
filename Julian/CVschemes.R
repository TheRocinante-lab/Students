#CV schemes 
#started 17-12-21

#generate random balanced data
n.GID = 100
n.Env = 4

data = data.frame(GID = rep(paste("GID",seq(n.GID),sep=""),by=n.Env),
          Env = rep(paste("Env",seq(n.Env),sep=""),each=n.GID),
          Yield = rnorm(n.Env*n.GID))

#ranomized index for testing purposes
random.data = data[sample(seq(nrow(data)),nrow(data)),]
row.names(random.data) = seq(nrow(random.data))

cv2.index = function(data,
              K = 5,
              Reps = 10,
              GID.name = "GID",
              Env.name = "Env"
              ){
  
  n.GID = length(unique(data[,GID.name]))
  n.Env = length(unique(data[,Env.name]))
  n.GxE = nrow(data)
  
  fold.size = rep(n.GxE%/%K,K)
  fold.size = fold.size + c(rep(1,n.GxE%%K),rep(0,K-n.GxE%%K))
  
  output = list()
  for (r in 1:Reps){
    full.index = sample(seq(n.GxE),n.GxE)
    folds = list()
    sorted.index = c()
    
    end = 0
    for (k in 1:K){
      start = end+1
      end = end + fold.size[k]
      folds[[paste("K",k,sep="")]] = sort(full.index[start:end])
      sorted.index = c(sorted.index, sort(full.index[start:end]))
    }
    
    output[[paste("R",r,sep="")]] = list(full.index = sorted.index,
                                         folds = folds)
  }
  return(output)
}
  

cv1.index = function(data,
               K = 5,
               Reps = 10,
               GID.name = "GID",
               Env.name = "Env"
){
  
  n.GID = length(unique(data[,GID.name]))

  fold.size = rep(n.GID%/%K,K)
  fold.size = fold.size + c(rep(1,n.GID%%K),rep(0,K-n.GID%%K))
  
  output = list()
  for (r in 1:Reps){
    full.index = sample(seq(n.GID),n.GID)
    folds = list()
    sort.index = c()
    
    end = 0
    for (k in 1:K){
      start = end+1
      end = end + fold.size[k]
      test.lines = unique(data[,GID.name])[full.index[start:end]]
      folds[[paste("K",k,sep="")]] = sort(which(data[,GID.name] %in% test.lines))
      sort.index = c(sort.index,sort(which(data[,GID.name] %in% test.lines)))
    }
    
    output[[paste("R",r,sep="")]] = list(full.index = sort.index,
                                         folds = folds)
  }
  return(output)
}


cv0.index = function(data,
               K = NULL,
               Reps = NULL,
               GID.name = "GID",
               Env.name = "Env"
){
  n.Env = length(unique(data[,Env.name]))
  
  if (is.null(K)){
    K = n.Env
    Reps = 1
  }
  
  fold.size = rep(n.Env%/%K,K)
  fold.size = fold.size + c(rep(1,n.Env%%K),rep(0,K-n.Env%%K))
  
  output = list()
  for (r in 1:Reps){
    full.index = sample(seq(n.Env),n.Env)
    folds = list()
    sort.index = c()
    
    end = 0
    for (k in 1:K){
      start = end+1
      end = end + fold.size[k]
      test.env = unique(data[,Env.name])[full.index[start:end]]
      folds[[paste("K",k,sep="")]] = sort(which(data[,Env.name] %in% test.env))
      sort.index = c(sort.index,sort(which(data[,Env.name] %in% test.env)))
    }
    
    output[[paste("R",r,sep="")]] = list(full.index = sort.index,
                                         folds = folds)
  }
  return(output)
}

cv00.index = function(data,
               K = 5,
               Reps = 10,
               GID.name = "GID",
               Env.name = "Env"
){
  
  cv0.object = cv0.index(data)
  cv0.index = cv0.object$R1$folds
  
  n.GID = length(unique(data[,GID.name]))
  n.Env = length(unique(data[,Env.name]))
  fold.size = rep(n.GID%/%K,K)
  fold.size = fold.size + c(rep(1,n.GID%%K),rep(0,K-n.GID%%K))
  
  output = list()
  
  for (r in 1:Reps){
    full.index = sample(seq(n.GID),n.GID)
    folds = list()
    sort.index = c()
    random.env = sample(seq(n.Env),n.Env)
    for (e in 1:length(cv0.index)){
      subfolds = list()
      env.index = cv0.index[[random.env[e]]]
      end = 0
      for (k in 1:K){
        start = end+1
        end = end + fold.size[k]
        test.lines = unique(data[,GID.name])[full.index[start:end]]
        subfolds[[paste("K",e,".",k,sep="")]] = sort(env.index[data[env.index,]$GID %in% test.lines])
        sort.index = c(sort.index,sort(env.index[data[env.index,]$GID %in% test.lines]))
      }
      folds[[paste("K",e,sep="")]] = subfolds
    }
    output[[paste("R",r,sep="")]] = list(full.index = sort.index,
                                         folds = folds)
  }
  return(output)
}



a00 = cv00.index(random.data)
a0 = cv0.index(random.data)
a1 = cv1.index(random.data)
a2 = cv2.index(random.data)

#########TESTING
### K = 5, lines = 100, env = 4

## cv2 tested lines and tested enviroments
# we expect more than lines/K = 20 didfferent lines (actually, 63.2% )
  # 0.632 rule: We expect (1-exp(-1))*100 = 63.2% of all n individuals in 
  # a sampling of size n with replacement.
  # 
# we expect and more than 1 different environment in each fold (actually, all)
length(unique(random.data[a2$R1$folds$K1,]$GID))
length(unique(random.data[a2$R1$folds$K1,]$Env))

## cv1 untested lines in tested environments
# lines/k = 20 different lines is guaranteed
# we expect and more than 1 different environment in each fold (actually, all)
length(unique(random.data[a1$R1$folds$K1,]$GID))
length(unique(random.data[a1$R1$folds$K1,]$Env))

## cv0 tested lines in untested environments
# all the lines are guaranteed to be in each fold
# unique environments is guaranteed to be 1 in each fold
length(unique(random.data[a0$R1$folds$K1,]$GID))
length(unique(random.data[a0$R1$folds$K1,]$Env))

## cv00 untested lines in untested environments
# more complex, we need to remove one environment but also some lines
# in all the other environments, like combining cv1 and cv0
# each fold follows the same properties than cv0
# the basic unit is the subfold

# lines/k = 20 different lines is guaranteed
# unique lines is also guaranteed to be lines/K = 20 in each subfold
# unique environments is guaranteed to be 1 in each subfold

length(unique(random.data[a00$R1$folds$K1$K1.1,]$GID))
length(unique(random.data[a00$R1$folds$K1$K1.1,]$Env))
rm(a0, a00, a1, a2)

######### split function ##############################
operation<- function(FUN,
                     data,
                     K,
                     Reps)
{FUN(data,K=K,Reps = Reps)}

split.set = function(cv.object,
                     cv.scheme,
                     r,
                     k,
                     e = NULL){
  
  if (cv.scheme %in% c('cv0','cv1','cv2')){
    test.set = cv.object[[r]]$folds[[k]]
    train.set = c()
    for (nk in 1:length(cv.object[[r]]$folds)){
      if (nk != k){
        train.set = c(train.set,cv.object[[r]]$folds[[nk]])
      }
    }
    train.set = sort(train.set)
  }
  
  else if (cv.scheme %in% c('cv00')){
    test.set = cv.object[[r]]$folds[[e]][[k]]
    train.set = c()
    for (ne in 1:length(cv.object[[r]]$folds)){
      if (ne != e){
        for (nk in 1:length(cv.object[[r]]$folds[[ne]])){
          if (nk != k){
            train.set = c(train.set, cv.object[[r]]$folds[[ne]][[nk]])
          }
        }
      }
    }
    train.set = sort(train.set)
  }
  else{
    stop("Invalid CV scheme. Allowed schemes: 'cv00', 'cv0', 'cv1', 'cv2'")
  }

  return(list(TRS.index = train.set,
              TS.index = test.set))
}

############## TESTING

### cv2
cv.object = cv2.index(data)
sp = split.set(cv.object,'cv2',1,1)
#here we expect a high proportion of test lines in the train set
sum(unique(data[sp$TS.index,]$GID) %in% 
      unique(data[sp$TRS.index,]$GID))/
  length(unique(data[sp$TRS.index,]$GID))
# and all the environments in both test and train
sum(unique(data[sp$TS.index,]$Env) %in% 
      unique(data[sp$TRS.index,]$Env))/
  length(unique(data[sp$TRS.index,]$Env))

### cv1
cv.object = cv1.index(data)
sp = split.set(cv.object,'cv1',1,1)
#cv1 guarantees no overlap between test and train lines
sum(unique(data[sp$TS.index,]$GID) %in% 
      unique(data[sp$TRS.index,]$GID))
#but a full overlap of environments
sum(unique(data[sp$TS.index,]$Env) %in% 
      unique(data[sp$TRS.index,]$Env))/
  length(unique(data[sp$TRS.index,]$Env))

### cv0
cv.object = cv0.index(data)
sp = split.set(cv.object,'cv0',1,1)
#cv0 guarantees a full overlap between test and train lines
sum(unique(data[sp$TS.index,]$GID) %in% 
      unique(data[sp$TRS.index,]$GID))/
  length(unique(data[sp$TRS.index,]$GID))
#cv0 guarantees no overlap between test and train environments
sum(unique(data[sp$TS.index,]$Env) %in% 
      unique(data[sp$TRS.index,]$Env))/
  length(unique(data[sp$TRS.index,]$Env))

### cv00
cv.object = cv00.index(data)
sp = split.set(cv.object,'cv00',1,1,1)
#cv00 guarantees no overlap between both lines and environments in train and test sets
sum(unique(data[sp$TS.index,]$GID) %in% 
      unique(data[sp$TRS.index,]$GID))/
  length(unique(data[sp$TRS.index,]$GID))

sum(unique(data[sp$TS.index,]$Env) %in% 
      unique(data[sp$TRS.index,]$Env))/
  length(unique(data[sp$TRS.index,]$Env))

rm(sp, cv.object)

### example with simulated random data
# lets try the tough one

cv.object = cv00.index(data)

for (r in 1:length(cv.object)){
  for (e in 1:length(cv.object[[r]]$folds)){
    for (k in 1:length(cv.object[[r]]$folds[[e]])){
      sp = split.set(cv.object,'cv00',r,k,e)
      train.set = data[sp$TRS.index,]
      test.set = data[sp$TS.index,]
      
      #Model.fit(Train)
      #Model.predict(Test)
      #Stack(Test GEBVs)
      
    }
  }
  #Corr(Stacked GEBVs,Phenotype)
  #Stack correlation
}
#return vector of correlations
#transform in dataframe with columns: Model, Rep, Corr
#maybe other big loop and the column CVScheme



