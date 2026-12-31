# Exécuter depuis le répertoire contenant index.qmd. R de base.
source("R/moteur.R",encoding="UTF-8")
d <- read.csv2("donnees/Etude_guidee.csv",fileEncoding="UTF-8")
for(retrait in c(FALSE,TRUE)){
 z <- if(retrait) subset(d,Abandon=="Non") else d
 g <- data.frame(A=factor(z[[1]],c("Exposé","Exercices")),B=factor(z[[2]],c("Différée","Immédiate")))
 Y <- as.matrix(z[3:4])
 a <- analyser(list(g=g,Y=Y))
 print(a$n);print(a$M); print(a$E);print(a$axes[["A:B"]]$H)
 print(a$tab[1:3,]);print(a$axes[["A:B"]]$uni);print(simples(a,"A"))
 print(moyennesEffet(a,"A","II")$M)
 for(t in c("I","II","III")){
 q <- projections(a$cells,a$niveaux,a$n,t)
 print(t); print(vapply(q,function(x)pillai(hypothese(x,a$M,a$n),a$E,ncol(x),a$df)[["p"]],numeric(1)))
 }
 if(!retrait)stopifnot(abs(a$tab$p[3]-.006020239)<1e-7)
}
for(cv in c("petites","grandes","egales")){
 pars <- list(k=c(2,2),n=20,p=2,rho=.3,graine=2026,intensites=c(A=0,B=0,AB=0),profil="commun",desequilibre=.5,covariances=cv)
 r <- rejets(pars,2000)$sig
 print(cv);print(colMeans(r[1:250,]));print(colMeans(r))
}
for(s in scenariosAnova)print(demoAnova(s,4))

# Compléments de la deuxième édition
a <- analyser(list(g=data.frame(A=factor(d[[1]],c("Exposé","Exercices")),B=factor(d[[2]],c("Différée","Immédiate"))),Y=as.matrix(d[3:4])))
S <- a$E/a$df
L <- rbind(c(-1,1,0,0),c(0,0,-1,1),c(-1,0,1,0),c(0,-1,0,1),c(1,-1,-1,1))
est <- L%*%a$M
marge <- qt(.975,a$df)*sqrt(outer(rowSums(L^2)/40,diag(S)))
print(round(cbind(est,est-marge,est+marge),4))
print(simples(a,"B"));print(a$axes[[3]]$structure)
print(cor(a$Y));print(cov2cor(S))
print(sqrt(diag(S)));print(a$axes[[3]]$lambda)
print(sqrt(2*156/155*qf(.95,2,155))*sqrt(diag(S)/20))
print(aggregate(a$Y,a$g,sd))
for(n in c(10,20,40,80)){
 pars <- list(k=c(2,2,2),n=n,p=2,rho=.3,graine=2026,intensites=c(A=0,B=0,AB=0,C=0,AC=0,BC=0,ABC=.15),profil="commun")
 r <- rejets(pars,500)$sig[,"A:B:C"]
 print(c(n,sum(r),binom.test(sum(r),500)$conf.int))
}
for(nom in c("Référence","Faible","Proches","Opposé","Contrôle")){
 pars$n <- 40
 pars$rho <- if(nom=="Proches") .7 else .3
 pars$profil <- if(nom=="Opposé") "oppose" else "commun"
 pars$intensites["ABC"] <- switch(nom,Faible=.1,Contrôle=0,.15)
 print(c(nom,sum(rejets(pars,500)$sig[,"A:B:C"])))
}
