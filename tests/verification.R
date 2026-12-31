# Moteur : plans équilibrés et déséquilibrés, comparés à stats::manova et,
# s'il est installé, à car::Anova (types II et III).
source("moteur.R")
eff <- c("A","B","AB","C","AC","BC","ABC")
def <- c(.3,.15,.55,0,0,0,.1)
nb <- 0
for(k in list(c(2,2),c(3,4),c(2,2,2),c(4,3,2),c(4,4,4)))for(p in 2:6)for(d in c(0,.4)){
 s <- simuler(k,14,p,.3,12,setNames(def,eff),desequilibre=d)
 a <- analyser(s)
 stopifnot(a$equilibre==(d==0),nrow(simples(a,"A"))==choose(k[1],2)*prod(k[-1]))
 x <- a$tab
 for(m in c("Pillai","Wilks","Hotelling-Lawley","Roy")){
  f <- if(length(k)==2)s$Y~A*B else s$Y~A*B*C
  r <- summary(manova(f,data=s$g),test=m)$stats; r <- r[-nrow(r),]
  ici <- x[x$Test==m,]
  # En déséquilibre, seule l'interaction maximale coïncide avec le type I.
  i <- if(d==0) seq_len(nrow(r)) else nrow(r)
  stopifnot(max(abs(as.matrix(ici[i,c("Valeur","F_approx","ddl1","ddl2","p")])-r[i,-1]))<1e-7)
 }
 stopifnot(all(x$borne==(x$Test=="Roy" & x$ddl1<vapply(x$Effet,function(e)a$axes[[e]]$q*p,numeric(1)) & vapply(x$Effet,function(e)length(a$axes[[e]]$lambda)>1,logical(1)))))
 if(d==0){t <- comparerTypes(a); stopifnot(max(abs(t$p_I-t$p_III),abs(t$p_II-t$p_III))<1e-9)}
 if(requireNamespace("car",quietly=TRUE)){
  g <- a$g; Y <- a$Y; ct <- setNames(rep(list(contr.sum),length(k)),names(g))
  m <- lm(if(length(k)==2)Y~A*B else Y~A*B*C,data=g,contrasts=ct)
  for(type in c("II","III")){
   an <- car::Anova(m,type=type); b <- analyser(s,type)
   for(e in names(b$axes)) stopifnot(max(abs(an$SSP[[e]]-b$axes[[e]]$H))<1e-7)
  }
 }
 nb <- nb+1
}
message(nb," plans validés")
# Refus explicites
s <- simuler(c(2,2),12,2,.3,1,setNames(def,eff))
essai <- function(o) tryCatch({analyser(o);""},error=conditionMessage)
stopifnot(grepl("Combinaison sans observation : A2 · B2",essai(list(g=s$g[1:36,],Y=s$Y[1:36,]))),
 grepl("au moins deux observations",essai(list(g=s$g[1:37,],Y=s$Y[1:37,]))),
 grepl("redondantes",essai(list(g=s$g,Y=cbind(s$Y,Y3=s$Y[,1]+s$Y[,2])))),
 grepl("Aucune variation",essai(list(g=s$g,Y=cbind(s$Y,Y3=5)))))
# Taux d'erreur de type I, plan déséquilibré
pars <- list(k=c(2,3),n=15,p=3,rho=.3,graine=1,intensites=setNames(c(0,.5,0,0,0,0,0),eff),profil="varie",desequilibre=.5)
r <- rejets(pars,2000)
stopifnot(identical(unname(r$nul),c(TRUE,FALSE,TRUE)),all(abs(colMeans(r$sig)[c(1,3)]-.05)<.017))
message("Refus et taux de type I validés")
# M de Box : trois raisons de ne pas conclure, chacune nommée
nul <- setNames(rep(0,7),eff)
s <- simuler(c(2,2),20,2,.3,1,nul); s$Y[1:20,1] <- 3
b <- analyser(s)$box; stopifnot(b$statut=="singulier",grepl("A1 · B1.*Y1",b$cellules))
s <- simuler(c(2,2),20,4,.3,1,nul); j <- c(1:3,21:80)
b <- analyser(list(g=s$g[j,],Y=s$Y[j,]))$box; stopifnot(b$statut=="effectif",b$cellules=="A1 · B1")
stopifnot(analyser(simuler(c(2,2),8,6,.3,1,nul))$box$statut=="fragile",analyser(simuler(c(2,2),30,3,.3,1,nul))$box$statut=="ok")
# Type II : les moyennes décrites sont celles que compare le test. Avec deux
# modalités, H est proportionnelle au produit de leur écart.
for(k in list(c(2,3),c(2,2,3))){
 s <- simuler(k,14,3,.3,2,setNames(c(.4,.3,.6,.2,.1,0,.2),eff),desequilibre=.5); garde <- -c(1:4,60:66)
 a <- analyser(list(g=s$g[garde,],Y=s$Y[garde,]),"II")
 d <- diff(moyennesEffet(a,"A")$M)[1,]; h <- a$axes$A$H/outer(d,d)
 stopifnot(diff(range(h))/mean(h)<1e-8,!moyennesEffet(a,tail(names(a$axes),1))$ajustees)
}
# Borne de Roy : jamais arrondie vers le haut, aucune conclusion abusive
library(ggplot2); source("affichage.R")
stopifnot(pfr(.01989,TRUE)=="≥ 0,0198",pfr(1.39e-24,TRUE)=="borne < 0,0001",grepl("ne permet pas de déterminer",noteRoy(1.39e-24,2)),!grepl("au moins égale",noteRoy(1.39e-24,2)))
message("Box, type II et borne de Roy validés")
