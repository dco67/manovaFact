source("app.R")
stopifnot(identical(issue14(c(FALSE,FALSE,TRUE,TRUE),c(FALSE,TRUE,FALSE,TRUE)),
 c("Non-rejet correct","Erreur de type I","Erreur de type II","Détection correcte")))
for(k in list(c(2,2),c(3,4),c(2,2,2),c(4,3,2),c(4,4,4))){
 for(p in c(2,4,6)){
  pars <- list(k=k,n=10,p=p,rho=.4,graine=2026,intensites=setNames(c(.2,0,.1,0,0,0,.45),eff))
  for(des in c(0,.4)){
  obj <- do.call(simuler,c(pars,desequilibre=des))
  ix <- sample.int(nrow(obj$Y))
  a <- analyser(lapply(obj,function(x)x[ix,,drop=FALSE]))
  d <- decisions14(a,pars)
  stopifnot(all(d$p==a$tab$p[a$tab$Test=="Pillai"]))
  for(pop in c(FALSE,TRUE)){
   b <- composantes(a,pop)
   stopifnot(max(abs(Reduce('+',b$termes,init=b$base)-b$M))<1e-9)
   for(f in names(b$termes)){
    H <- crossprod(b$termes[[f]]*sqrt(b$n))
    if(!pop&&des==0)stopifnot(max(abs(a$axes[[f]]$H-H))<1e-7)
    if(pop)stopifnot((max(abs(H))<1e-8)==(pars$intensites[gsub(":","",f)]==0))
   }
  }
  }
 }
}
S <- matrix(c(1,.6,.6,2),2)
z <- ellipse14(S,sqrt(qchisq(.95,2)))
stopifnot(max(abs(mahalanobis(z,c(0,0),S)-qchisq(.95,2)))<1e-8)
message("30 plans, 4 décisions et ellipse validés")
pars <- list(k=c(2,2),n=20,p=2,rho=.3,graine=17,intensites=setNames(c(0,.1,0,0,0,0,0),eff))
z <- decisions14(analyser(do.call(simuler,pars)),pars)
stopifnot(identical(z$Bilan,c("Erreur de type I","Erreur de type II","Non-rejet correct")))
