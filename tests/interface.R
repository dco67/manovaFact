# Compte rendu, importation et serveur complet.
source("app.R")
for(k in list(c(2,2),c(4,3),c(2,3,4),c(4,4,4)))for(d in c(0,.4)){
 s <- simuler(k,20,3,.3,1,setNames(def,eff),desequilibre=d)
 s$noms <- c('Méthode','Contexte','Jour')[seq_along(k)]
 a <- analyser(s)
 for(f in names(a$axes)){
  v <- article16(a,f)
  stopifnot(length(v)==6,!anyNA(v),all(nzchar(v)),!any(grepl("NA|[0-9]\\.[0-9]",v)),all(names(tableau16(a,f))[seq_along(facteurs(f))]%in%s$noms))
 }
}
# Importation : encodages, séparateurs, décimales et lignes incomplètes
s <- simuler(c(2,2),12,2,.3,3,c(A=.3,B=.2,AB=.3))
D <- data.frame("Méthode"=c("Active","Classique")[s$g$A],Retour=c("Oui","Non")[s$g$B],"Score (%)"=s$Y[,1],p=s$Y[,2],check.names=FALSE)
ecrire <- function(sep,dec,codage){f <- tempfile();x <- capture.output(write.table(D,sep=sep,dec=dec,row.names=FALSE));writeBin(iconv(paste0(paste(x,collapse="\r\n"),"\r\n"),"UTF-8",codage,toRaw=TRUE)[[1]],f);f}
for(z in list(c(";",",","UTF-8"),c(";",".","latin1"),c(",",".","latin1"),c("\t",",","UTF-8"))){
 d <- lireCSV(ecrire(z[1],z[2],z[3]))
 stopifnot(identical(names(d),names(D)),max(abs(d[[3]]-D[[3]]))<1e-12,nrow(d)==48,setequal(candidats(d)$fac,c("Méthode","Retour")),setequal(candidats(d)$vd,c("Score (%)","p")))
}
D[["p"]][3] <- NA; D$Retour[7] <- NA
z <- preparer(D,c("Méthode","Retour"),c("Score (%)","p"))
stopifnot(z$exclus==2,nrow(z$Y)==46,!analyser(z)$equilibre)
testServer(server,{
 session$setInputs(source="csv",sep="auto",decimal="auto",style16="note",mode="all",typeSC="III",horizontal="A",ligne="B",focal="A",exemple=1)
 session$setInputs(montrer16=1,brouillon="Mon essai de texte",demoCas="nul",demoP="4")
 session$setInputs(fac=c("Methode","Retour","Contexte"),vd=c("Rappel","Precision","Transfert"),focus="A:B:C",cas="1")
 stopifnot(grepl("Methode, Retour et Contexte",paste(readLines(output$txt16),collapse=" ")),readLines(output$txt16)[3]=="Mon essai de texte",grepl("Methode × Retour × Contexte",output$tests$html),output$inegal=="non")
 for(i in seq_along(defis)){
  session$setInputs(cas=as.character(i))
  # Une mauvaise réponse explique l'erreur sans donner la solution.
  faux <- setdiff(1:3,defis[[i]]$bonne)[1]
  do.call(session$setInputs,setNames(list(as.character(faux)),paste0("repD",i)))
  session$setInputs(validerD=100+i)
  stopifnot(grepl("Pas tout à fait",output$retourD$html),!grepl("confirmée",output$retourD$html),identical(which(is.na(erreursDefis[[i]])),as.integer(defis[[i]]$bonne)))
  do.call(session$setInputs,setNames(list(as.character(defis[[i]]$bonne)),paste0("repD",i)))
  session$setInputs(validerD=200+i)
  stopifnot(grepl("confirmée",output$retourD$html))
 }
 print(output$progressD)
 h <- paste(readLines(output$rapport),collapse="\n")
 stopifnot(grepl("data:image/png",h),grepl("<style>body",h,fixed=TRUE),grepl("M de Box",h),!grepl("intensites",h))
 # Étude guidée, avec et sans abandons
 for(ab in c(FALSE,TRUE)){
  session$setInputs(source="etude",abandons=ab); session$setInputs(focus="A:B")
  stopifnot(output$inegal==(if(ab)"oui" else "non"))
  for(id in names(filContenu)) stopifnot(nchar(output[[paste0("fil_",id)]])>60,!grepl("NA|NULL",output[[paste0("fil_",id)]]))
  session$setInputs(rien=ab)
 }
 # Type II avec interaction : précaution partout, moyennes ajustées dans le texte
 session$setInputs(typeSC="II",focus="A")
 for(k in c("avisTest","avisAxes","avisGeo","avisRed")) stopifnot(grepl("Type II et interactions",output[[k]]$html))
 stopifnot(grepl("ajustées",paste(readLines(output$txt16),collapse=" ")),grepl("(type II)",output$marg$html,fixed=TRUE))
 session$setInputs(typeSC="III"); stopifnot(is.null(output$avisTest$html)||!nzchar(output$avisTest$html))
 session$setInputs(demoGo=1); stopifnot(grepl("fausse alerte",output$demoTexte))
 session$setInputs(source="csv")
 # Même plan, rendu déséquilibré par des valeurs manquantes
 d <- read.csv2("Exemple.csv"); d$Rappel[c(2,5,9,60,61)] <- NA; f <- tempfile(); write.csv2(d,f,row.names=FALSE)
 session$setInputs(file=data.frame(datapath=f)); session$setInputs(focus="A:B",mode="one")
 stopifnot(output$inegal=="oui",grepl("5 lignes incomplètes",output$avis$html),nzchar(output$types$html),grepl("type III",paste(readLines(output$txt16),collapse=" ")))
})
