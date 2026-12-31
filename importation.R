# ---------------------------------------------------------------------------
# Lecture d'un CSV : encodage, séparateur et décimales détectés au besoin.
# ---------------------------------------------------------------------------
lireCSV <- function(chemin,sep="auto",dec="auto",max=20000){
  brut <- readBin(chemin,"raw",file.size(chemin))
  stopif(!length(brut),"Le fichier est vide.")
  if(length(brut)>2&&identical(brut[1:3],as.raw(c(0xEF,0xBB,0xBF)))) brut <- brut[-(1:3)]
  stopif(any(brut==0),"Ce fichier n’est pas un CSV. S’il vient d’Excel, enregistrez-le d’abord au format CSV.")
  texte <- rawToChar(brut)
  codage <- "UTF-8"
  if(!validUTF8(texte)){ texte <- iconv(texte,"windows-1252","UTF-8",sub="?"); codage <- "Windows-1252" }
  Encoding(texte) <- "UTF-8"
  lignes <- strsplit(texte,"\r\n|\n|\r")[[1]]
  lignes <- lignes[nzchar(trimws(lignes))]
  stopif(length(lignes)<2,"Le fichier ne contient pas de ligne de données.")
  stopif(length(lignes)-1>max,"Le fichier dépasse 20 000 lignes.")
  if(sep=="tab") sep <- "\t"
  if(sep=="auto"){
    n <- vapply(c(";",",","\t"),function(s)sum(gregexpr(s,gsub('"[^"]*"',"x",lignes[1]),fixed=TRUE)[[1]]>0),numeric(1))
    stopif(all(n==0),"Aucun séparateur reconnu. Les colonnes doivent être séparées par un point-virgule, une virgule ou une tabulation.")
    sep <- c(";",",","\t")[which.max(n)]
  }
  if(dec=="auto"){
    cases <- gsub('"',"",trimws(unlist(strsplit(head(lignes[-1],300),sep,fixed=TRUE))))
    dec <- if(sep!=","&&sum(grepl("^[-+]?[0-9]*,[0-9]+([eE][-+]?[0-9]+)?$",cases))>sum(grepl("^[-+]?[0-9]*\\.[0-9]+([eE][-+]?[0-9]+)?$",cases))) "," else "."
  }
  stopif(sep==","&&dec==",","Le séparateur et la décimale ne peuvent pas être tous deux une virgule.")
  d <- tryCatch(read.table(text=lignes,header=TRUE,sep=sep,dec=dec,comment.char="",quote='"',strip.white=TRUE,
         check.names=FALSE,stringsAsFactors=FALSE,encoding="UTF-8",na.strings=c("NA","","N/A","ND",".")),
       error=function(e) stop("Les lignes n’ont pas toutes le même nombre de colonnes. Vérifiez le séparateur.",call.=FALSE))
  stopif(ncol(d)<4,"Il faut au moins quatre colonnes : deux facteurs et deux VD. Vérifiez le séparateur.")
  names(d) <- make.unique(ifelse(nzchar(trimws(names(d))),trimws(names(d)),"Sans nom"),sep=" ")
  attr(d,"lecture") <- sprintf("%d lignes lues · séparateur %s · décimale %s · encodage %s",nrow(d),
    switch(sep,";"="point-virgule",","="virgule","tabulation"),if(dec==",")"virgule" else "point",codage)
  d
}
# Colonnes proposées comme facteurs : de deux à quatre valeurs distinctes.
candidats <- function(d){
  nb <- vapply(d,function(x)length(unique(x[!is.na(x)])),integer(1))
  list(fac=names(d)[nb%in%2:4],vd=names(d)[vapply(d,is.numeric,logical(1))&nb>4])
}
# Retire les lignes incomplètes et indique combien.
preparer <- function(d,f,v){
  z <- d[c(f,v)]
  ok <- stats::complete.cases(z)&apply(as.matrix(z[v]),1,function(x)all(is.finite(x)))
  z <- z[ok,,drop=FALSE]
  g <- as.data.frame(lapply(z[f],factor)); names(g) <- f
  Y <- as.matrix(z[v]); dimnames(Y) <- list(NULL,v)
  list(g=g,Y=Y,noms=f,exclus=sum(!ok))
}
