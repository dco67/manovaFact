# Décomposition des moyennes de cellules en contributions, chaque cellule
# recevant le même poids.
composantes <- function(a,population=FALSE){
  M <- if(population) a$muCell else a$M
  stopifnot(!is.null(M))
  colnames(M) <- colnames(a$Y)
  list(M=M,base=matrix(colMeans(M),nrow(M),ncol(M),byrow=TRUE,dimnames=dimnames(M)),
       termes=contributions(a$cells,a$niveaux,M),g=a$cells,id=a$id,n=a$n)
}
ellipse14 <- function(S,rayon){
  u <- seq(0,2*pi,length.out=121)
  rayon*cbind(cos(u),sin(u))%*%chol(S)
}
# Axes de la paire affichée uniquement. Les lignes représentent les directions
# des coefficients discriminants dans le repère des deux VD.
directions14 <- function(S,H){
  W <- solve(chol(S))
  e <- eigen(crossprod(W,H%*%W),symmetric=TRUE)
  ix <- which(e$values>max(e$values,1)*1e-10)
  A <- W%*%e$vectors[,ix,drop=FALSE]
  if(length(ix)) A <- sweep(A,2,sqrt(colSums(A^2)),"/")
  A
}
issue14 <- function(actif,rejet){
  ifelse(actif,ifelse(rejet,"Détection correcte","Erreur de type II"),
         ifelse(rejet,"Erreur de type I","Non-rejet correct"))
}
decisions14 <- function(a,pars){
  t <- a$tab[a$tab$Test=="Pillai",]
  b <- unname(pars$intensites[gsub(":","",t$Effet)])
  actif <- !unname(effetsNuls(a)[t$Effet])
  data.frame(Effet=lib(t$Effet),Amplitude=b,
             Population=ifelse(!actif,"Effet nul",ifelse(b==0,"Hypothèse pondérée fausse","Effet présent")),
             Pillai=t$Valeur,p=t$p,Décision=ifelse(t$p<.05,"Rejet","Non-rejet"),
             Bilan=issue14(actif,t$p<.05))
}
repetitions14 <- function(pars,B,avancer=function(x)NULL,type="III"){
  r <- rejets(pars,B,type,avancer)
  s <- colSums(r$sig)
  ci <- vapply(s,function(v)as.numeric(binom.test(v,B)$conf.int),numeric(2))
  data.frame(Effet=lib(colnames(r$sig)),Rejets=unname(s),Tirages=B,
    Quantité=ifelse(r$nul,"Risque de type I","Puissance"),Fréquence=pc(s/B),
    IC_inf=pc(ci[1,]),IC_sup=pc(ci[2,]),Erreurs=unname(ifelse(r$nul,s,B-s)),
    Type=ifelse(r$nul,"I","II"),row.names=NULL)
}
