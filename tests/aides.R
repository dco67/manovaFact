# Fenêtres d'aide : fiches complètes, interprétations de tous les plans, exemples exacts.
source("app.R")
h=as.character(ui)
stopifnot(length(gregexpr('id="info_',h)[[1]])==length(notices))
for(v in c(.444,-.444)){
 x=scale(c(-1,1,-1,1));y=scale(c(1,1,-1,-1));r=cbind(Y2=c(x),Y6=c(v*x+sqrt(1-v^2)*y))
 txt=as.character(lectureCorr(list(R=r,Y=r)))
 stopifnot(grepl("19,7 %",txt),grepl(if(v>0)"tend à se situer au-dessus" else "tend à se situer au-dessous",txt))
}
# Chaque fiche a ses rubriques et renvoie à des chapitres qui existent.
for(n in names(notices)){
 z <- notices[[n]]
 stopifnot(all(c("titre","question","texte","exemple","ecran","erreur","suite","chapitres")%in%names(z)),length(names(z$ecran))==length(z$ecran),all(nzchar(names(z$ecran))),
  all(as.character(z$chapitres)%in%names(chapitresManuel)),grepl(paste0("info_",n,'"'),h),nzchar(as.character(fenetreAide(z,p("x")))))
}
# Liens vers le manuel : complets avec l'adresse, avec ou sans barre finale, absents sans elle.
stopifnot(grepl('href="https://dcstats.org/manovaFact/"',h,fixed=TRUE))
officielle <- adresseManuel
for(u in c("https://exemple.org/manuel","https://exemple.org/manuel/")){
 adresseManuel <- u
 stopifnot(grepl('href="https://exemple.org/manuel/chapitres/08-interactions.html"',as.character(lienChapitre(8)),fixed=TRUE))
}
adresseManuel <- ""; stopifnot(is.character(lienChapitre(8)),is.null(lienManuel("Manuel")))
adresseManuel <- officielle
texte <- function(x) gsub("[[:space:]\u00a0]+"," ",gsub("<[^>]+>"," ",as.character(insecables(tagList(x)))))
# Exemples chiffrés des fiches
stopifnot(mean(c(60,70,80))==70,mean(c(50,55,75))==60,(10*60+30*80)/40==75,all.equal(p.adjust(c(.02,.04),"holm"),c(.04,.04)),(76-68)-(68-66)==6,200/250==.8)
# Étude guidée : nombres de référence et sens des écarts
e <- analyser(lireEtude())
t <- texte(lireProfils(e,"A","B"))
for(m in c("+2,18","+7,80","−0,93","+9,93","p = 0,0060","Garde le même sens, mais grandit","Change de sens")) stopifnot(grepl(m,t,fixed=TRUE))
t <- texte(lireUni(e,"A:B")); stopifnot(grepl("0,1144",t),grepl("0,0027",t),grepl("détecté pour Rédaction, mais pas pour Compréhension",t))
t <- texte(lireSimple(e,"A")); stopifnot(grepl("1 comparaison sur 2",t),grepl("+7,80 +9,93 0,0003",t,fixed=TRUE))
# Tous les volets « Interpréter », dans des plans variés : aucun trou, toutes les VD nommées.
verifier <- function(x,vd,toutes=TRUE){
 t <- texte(x)
 stopifnot(!grepl("\\bNA\\b|NaN|Inf\\b|NULL|character\\(0\\)|%[sd]",t),!grepl("[0-9]\\.[0-9]",t),!grepl("\\(s\\)|\\( |  ",t),!grepl(" [.,]",t))
 if(toutes) stopifnot(all(vapply(vd,function(v)grepl(v,t,fixed=TRUE),logical(1))))
}
cas <- list(analyser(lireEtude()),analyser(lireEtude(TRUE)),analyser(lireEtude(TRUE),"II"))
for(k in list(c(2,2),c(4,3),c(2,2,2),c(3,4,2),c(4,4,4)))for(d in c(0,.5))for(p in c(2,6)){
 s <- simuler(k,16,p,.3,4,setNames(def,eff),desequilibre=d); s$noms <- c("Méthode","Horaire","Niveau")[seq_along(k)]
 cas <- c(cas,list(analyser(s,if(d>0&&p==6)"II" else "III")))
}
D <- lireCSV("Exemple.csv"); D$Rappel[5] <- NA
cas <- c(cas,list(analyser(preparer(D,c("Methode","Retour","Contexte"),c("Rappel","Precision","Transfert")))))
petit <- simuler(c(2,2),8,6,.3,5,setNames(rep(0,7),eff)); cas <- c(cas,list(analyser(petit)))
for(a in cas){
 vd <- colnames(a$Y); f <- names(a$g)
 for(x in list(lireMoy(a),lireRaw(a),lireBox(a),lireProfils(a,f[1],f[2]),lireProfils(a,f[2],f[1]))) verifier(x,vd)
 verifier(lectureCorr(a,.3),vd,FALSE)
 for(u in f) verifier(lireSimple(a,u),vd)
 for(k in names(a$axes)){
  for(x in list(lireMarg(a,k),lireUni(a,k),lireStructure(a,k))) verifier(x,vd,!inherits(x,"x"))
  for(x in list(lectureTest(a,k),lireTypes(a,k),lireRacines(a,k))) verifier(x,vd,FALSE)
 }
 paires <- lapply(a$niveaux,function(n)c(1,n)); q <- length(f)
 for(et in c("1","12",if(q==3)c("123","12/3","1/23"),"1/2")){
  fixe <- if(grepl("/",et)) as.integer(strsplit(sub(".*/","",et),"")[[1]]) else integer()
  fx <- vector("list",q); for(i in fixe) fx[[i]] <- levels(a$cells[[i]])[1]
  pr <- paires; for(i in setdiff(seq_len(q),as.integer(strsplit(sub("/.*","",et),"")[[1]]))) pr[i] <- list(NULL)
  dd <- decomposer(a,f,unname(pr),et,fx)
  verifier(lireGlobalD(a,dd),vd); verifier(lireCalcul(a,dd,2),vd); verifier(lireHot(a,dd),vd)
 }
}
# Les écarts décrits par l'aide sont ceux du module de décomposition.
for(d in c(0,.5)){
 s <- simuler(c(3,4,2),12,3,.3,9,setNames(rep(.3,7),eff),desequilibre=d); a <- analyser(s); g <- a$cells
 x <- ecarts(a,c("A","B","C"))$D; y <- decomposer(a,c("A","B","C"),list(c(1,3),c(1,4),c(1,2)),"123",list(NULL,NULL,NULL))$detail$Estimation
 stopifnot(max(abs(x[,2]-x[,1]-y))<1e-9)
 x <- ecarts(a,c("B","A"))$D; for(i in 1:3) stopifnot(max(abs(x[,i]-decomposer(a,c("B","A","C"),list(c(1,4),NULL,NULL),"1/2",list(NULL,levels(g$A)[i],NULL))$detail$Estimation))<1e-9)
}
# Laboratoire et géométrie : cas guidé (graine 17), population masquée puis révélée.
testServer(server,{
 session$setInputs(source="sim",nf="2",A=2,B=2,C=2,p=2,n=20,seed=17,rho=.3,profil="varie",desequilibre=0,typeSC="III",m1=0,m2=.1,m3=0,m4=0,m5=0,m6=0,m7=0,
  focus="A",reveler=FALSE,pvd="Y1",gx="Y1",gy="Y2",gmode="obs",ell="disp",terms=c("A","B","A:B"),layers="vect",nbrep="50",mode="all",horizontal="A",ligne="B",focal="A")
 l <- function(id)texte(lecture14(id,module14,input,focus,o))
 stopifnot(grepl("Prenez d’abord vos décisions",l("dec")),grepl("Répéter le plan",l("rep")))
 session$setInputs(reveler=TRUE)
 stopifnot(grepl("erreur de type I\\.",l("dec")),grepl("Erreur de type II : B",l("dec")))
 session$setInputs(focus="B"); stopifnot(grepl("Essayez de doubler n",l("dec")),grepl("cellule",l("geo")))
 session$setInputs(repet=1); stopifnot(grepl("puissance",l("rep")),grepl("fausses alertes",l("rep")))
 session$setInputs(focus="A"); stopifnot(grepl("fausse alerte",l("rep")))
 for(id in c("geo","dec","rep","ecart")) verifier(lecture14(id,module14,input,focus,o),"",FALSE)
 session$setInputs(gmode="pop"); verifier(lecture14("geo",module14,input,focus,o),"",FALSE)
 cat(l("dec"),"\n",l("rep"),"\n",l("ecart"),"\n",l("geo"),"\n")
 session$setInputs(source="etude"); stopifnot(grepl("Choisissez Simulation",l("dec")))
})
cat("Aide : ",length(notices)," fenêtres, ",length(cas)," plans vérifiés.\n",sep="")
source("tests/decomposition.R")
