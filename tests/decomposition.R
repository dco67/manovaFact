source("moteur.R")
library(ggplot2)
source("affichage.R")
source("decomposition.R")
nb <- 0
for(k in list(c(2,2),c(4,3),c(2,2,2),c(3,4,2),c(4,4,4))){
for(des in c(0,.5)){
 a <- analyser(simuler(k,18,3,.25,1,c(A=.33,B=.12,ABC=.4),desequilibre=des))
 for(order in if(length(k)==2)c("AB","BA") else c("ABC","ACB","BAC","BCA","CAB","CBA")){
 f <- strsplit(order,"")[[1]]
 for(s in if(length(k)==2)c("1","12","1/2") else c("1","12","123","12/3","1/2","1/23")){
  d <- decomposer(a,f,lapply(a$g[f],function(x)c(1,nlevels(x))),s,lapply(a$g[f],function(x)levels(x)[2]))
  for(j in 1:3)stopifnot(abs(tail(calculD(d,j)$Résultat,1)-d$detail$Estimation[j])<1e-8)
  if(!length(d$fixed)){
   n <- paste(sort(f[d$vary]),collapse=":")
   r <- subset(a$tab,Effet==n & Test=="Pillai")
   stopifnot(abs(r$Valeur-d$omnibus$Pillai)<1e-8,abs(r$F_approx-d$omnibus$F_approx)<1e-8)
  }
  if(all(sapply(a$g[f[d$vary]],nlevels)==2))stopifnot(abs(d$omnibus$p-d$contrast$p)<1e-8)
  nb <- nb+1
 }
 }
 }
}
stopifnot(nb==240)
print(nb)
