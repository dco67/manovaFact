# ---------------------------------------------------------------------------
# Fenêtres d'aide : une par carte de résultats. Les textes fixes se trouvent
# dans aide_textes.R. Ce fichier écrit le volet « Interpréter » à partir des
# résultats affichés, puis assemble la fenêtre.
# ---------------------------------------------------------------------------
boutons <- function(id){
 if(!is.null(id))actionButton(paste0("info_",id),"Aide",icon=icon("circle-question"),class="btn-sm btn-outline-primary",title=paste("Aide pour",notices[[id]]$titre))
}

# ---- Petits outils --------------------------------------------------------
# Décimales adaptées à l'échelle de la VD.
ecartType <- function(a,j) sqrt(a$E[j,j]/a$df)
decimales <- function(a,j){s <- ecartType(a,j); if(s>=1000) 1 else max(2,min(5,round(2-log10(s))))}
nb <- function(x,d=2) fr(x,d)
signe <- function(x,d=2){z <- nb(x,d); paste0(ifelse(x>0&grepl("[1-9]",z),"+",""),z)}
# Un titre en gras suivi d'une ou plusieurs phrases, réunies sans espace ajouté.
gras <- function(titre,...) p(strong(paste0(titre," ")),paste0(unlist(list(...)),collapse=""))
# « 0,93 point », « 7,80 points »
mesure <- function(a,x,d,avecSigne=TRUE) paste0(if(avecSigne)signe(x,d) else nb(x,d),if(!is.null(a$unite))paste0(" ",ifelse(abs(x)<2,sub("s$","",a$unite),a$unite)))
rapport <- function(...) div(class="modele",p(strong("Pour votre rapport, à adapter")),p(paste0("« ",gsub("« ([^»]*) »","“\\1”",paste0(unlist(list(...)),collapse=""))," »")))
sousPhrase <- function(x) paste0(tolower(substr(x,1,1)),substring(x,2))
groupes <- function(g) do.call(paste,c(lapply(g,as.character),sep=" · "))
pillaiDe <- function(a,k) a$tab[a$tab$Test=="Pillai"&a$tab$Effet==k,]
statPillai <- function(z) sprintf("V = %s, F(%s, %s) = %s, %s, η² partiel multivarié = %s",nb(z$Valeur,3),fr(z$ddl1,0),fr(z$ddl2,0),fr(z$F_approx,2),apa16(z$p),nb(z$eta2_multi,3))
nomEffet <- function(k,noms) paste(if(grepl(":",k))"l’interaction" else "l’effet de",lib(k,noms))
# Interactions détectées qui contiennent l'effet choisi.
interactionsActives <- function(a,k){
  t <- a$tab[a$tab$Test=="Pillai",]
  intersect(interactionsContenant(a,k),t$Effet[t$p<.05])
}
prudenceInteraction <- function(a,k){
  x <- interactionsActives(a,k)
  if(length(x)) gras("Prudence.",sprintf("%s : %s. L’effet de %s change donc selon le contexte. Une moyenne peut masquer des écarts de sens opposés.",
    if(length(x)>1)"Des interactions qui contiennent cet effet sont détectées" else "Une interaction qui contient cet effet est détectée",enumere(lib(x,a$noms)),lib(k,a$noms)))
}
# Écart entre la dernière et la première modalité du premier facteur de x,
# pour chaque modalité du deuxième. Avec trois facteurs : différence de ces
# écarts, pour chaque modalité du troisième. Une ligne par VD.
ecarts <- function(a,x){
  m <- moyennesEffet(a,paste(sort(x),collapse=":"))
  l <- lapply(a$cells[x],levels)
  v <- function(...){s <- c(...); i <- rep(TRUE,nrow(m$g)); for(r in seq_along(x)) i <- i&as.integer(m$g[[x[r]]])==s[r]; m$M[i,]}
  z <- lengths(l)
  D <- if(length(x)==1) cbind(v(z[1])-v(1)) else if(length(x)==2) vapply(seq_len(z[2]),function(i)v(z[1],i)-v(1,i),numeric(ncol(a$Y))) else
    vapply(seq_len(z[3]),function(i)(v(z[1],z[2],i)-v(1,z[2],i))-(v(z[1],1,i)-v(1,1,i)),numeric(ncol(a$Y)))
  dimnames(D) <- list(colnames(a$Y),if(length(x)>1) l[[length(x)]] else "")
  bout <- function(i)paste(tail(l[[i]],1),"−",l[[i]][1])
  list(D=D,nom=bout(1),nom2=if(length(x)==3)bout(2),contexte=if(length(x)>1)nomme(tail(x,1),a$noms))
}
# Phrase courte sur la ressemblance de plusieurs écarts. s = écart type résiduel.
constat <- function(d,s){
  r <- range(d)
  if(r[1]<0&&r[2]>0) return(if(min(abs(r))<.1*s)"Change de sens, mais un des écarts est proche de zéro" else "Change de sens")
  if(diff(r)<.1*s) return("Presque le même partout")
  if(length(d)>2) return("Garde le même sens, avec une ampleur différente")
  if(abs(d[2])>abs(d[1])) "Garde le même sens, mais grandit" else "Garde le même sens, mais diminue"
}
noteDixieme <- function() p(class="help-block","« Proche de zéro » et « presque le même » : moins d’un dixième de l’écart type résiduel.")
tableEcarts <- function(a,e,avecConstat=TRUE){
  z <- data.frame(VD=rownames(e$D),stringsAsFactors=FALSE)
  for(i in seq_len(ncol(e$D))) z[[colnames(e$D)[i]]] <- vapply(seq_len(nrow(e$D)),function(j)signe(e$D[j,i],decimales(a,j)),character(1))
  if(avecConstat) z[["Constat"]] <- vapply(seq_len(nrow(e$D)),function(j)constat(e$D[j,],ecartType(a,j)),character(1))
  tabAide(z)
}
# « +2,18 points (Différée) et +7,80 points (Immédiate) en Compréhension »
direEcarts <- function(a,e,j) paste(enumere(paste0(mesure(a,e$D[j,],decimales(a,j)),if(ncol(e$D)>1)paste0(" (",colnames(e$D),")"))),"pour",rownames(e$D)[j])
# Dans une phrase modèle, au plus trois VD.
premiers <- function(p) seq_len(min(p,3))
suiteVD <- function(p) if(p>3) p(class="help-block","Poursuivez de la même façon pour les autres VD.")

# ---- Corrélations ---------------------------------------------------------
lectureCorr <- function(a,rho=NULL){
 r <- cor(a$R)
 r[!upper.tri(r)] <- NA
 ix <- arrayInd(which.max(abs(r)),dim(r))
 i <- ix[1];j <- ix[2];v <- r[ix]
 n <- colnames(a$Y)
 brut <- cor(a$Y[,i],a$Y[,j])
 autres <- r[!is.na(r)]; autres <- autres[-which.max(abs(autres))]
 tagList(
  gras(paste(n[i],"et",n[j],"· r =",ch(v))),
  p(if(abs(v)<.0005)"Le lien linéaire estimé entre les écarts est pratiquement nul." else
    sprintf("Lorsqu’une personne se situe au-dessus de la moyenne de sa cellule sur %s, elle tend à se situer %s de la moyenne de cette même cellule sur %s.",n[i],if(v>0)"au-dessus" else "au-dessous",n[j]),
    if(abs(v)<.1&&abs(v)>=.0005)" Ce lien est toutefois très faible."),
  gras("Quelle force ?",sprintf("Le carré de cette corrélation vaut %s. C’est la part de la variation résiduelle que les deux mesures ont en commun. Le reste, soit %s, est propre à chacune.",pc(v^2),pc(1-v^2))),
  if(length(autres))gras("Les autres paires.",if(length(autres)==1)sprintf("L’autre paire donne r = %s.",ch(autres)) else sprintf("Les %d autres paires vont de r = %s à r = %s. Celle qui figure ici a la plus grande valeur absolue. Ce classement peut changer d’un échantillon à l’autre.",length(autres),ch(min(autres)),ch(max(autres)))),
  gras("Avant de retirer les différences entre cellules.",sprintf("La corrélation brute vaut %s.",ch(brut)),if(abs(brut-v)<.05)" Elle est proche de la corrélation résiduelle : les différences entre les cellules changent peu ce lien." else " L’écart avec la corrélation résiduelle vient des différences entre les moyennes des cellules."),
  if(!is.null(rho))gras("Dans la population simulée.",sprintf("Toutes les paires ont la même corrélation, soit %s.",ch(rho))),
  rapport(sprintf("À l’intérieur des cellules, %s et %s étaient %s (r = %s).",n[i],n[j],if(abs(v)<.1)"très peu corrélées" else if(v>0)"positivement corrélées" else "négativement corrélées",nb(v,2))))
}

# ---- Tests multivariés ----------------------------------------------------
lectureTest <- function(a,k){
 z <- pillaiDe(a,k)
 f <- facteurs(k)
 n <- nomme(f,a$noms)
 sig <- z$p<.05
 active <- interactionsActives(a,k)
 question <- switch(length(f),
  sprintf("En moyenne sur %s, les %d modalités de %s ont-elles le même profil ?",enumere(nomme(setdiff(names(a$g),f),a$noms)),nlevels(a$g[[f[1]]]),n[1]),
  sprintf("Les écarts entre les modalités de %s changent-ils selon %s%s ?",n[1],n[2],if(ncol(a$g)==3)paste(", en moyenne sur",nomme(setdiff(names(a$g),f),a$noms)) else ""),
  sprintf("L’interaction %s × %s change-t-elle selon la modalité de %s ?",n[1],n[2],n[3]))
 t4 <- a$tab[a$tab$Effet==k,]; un <- length(a$axes[[k]]$lambda)==1
 d3 <- t4$p[t4$Test!="Roy"]<.05
 tagList(
  gras("La question.",question),
  gras("La réponse.",if(sig) sprintf(c("Non (%s). Au moins deux modalités ont des profils moyens différents.",
     sprintf("Oui (%%s). Les données indiquent que ces écarts dépendent de %s.",n[2]),
     sprintf("Oui (%%s). Les données indiquent que cette interaction dépend de %s.",n[3]))[length(f)],ptexte(z$p)) else
     sprintf("Les données ne permettent pas de trancher (%s). Un effet trop faible pour être détecté avec cet échantillon reste possible.",ptexte(z$p))),
  gras("La taille.",sprintf("L’êta carré partiel multivarié vaut %s, sur une échelle de 0 à 1. Il décrit cet échantillon. Il ne dit pas si l’effet est utile en pratique.",nb(z$eta2_multi,3))),
  gras("Les quatre tests.",if(un)"Cet effet n’a qu’une dimension. Pillai, Wilks, Hotelling-Lawley et Roy donnent donc exactement le même F." else
     if(length(unique(d3))==1)"Pillai, Wilks et Hotelling-Lawley mènent à la même décision. Pour Roy, la valeur p affichée n’est qu’une borne." else
     "Pillai, Wilks et Hotelling-Lawley ne mènent pas tous à la même décision. Le résultat est proche du seuil. Gardez le critère choisi avant l’analyse."),
  prudenceInteraction(a,k),
  gras("Et maintenant ?",if(length(active))"Lisez d’abord l’interaction signalée ci-dessus." else if(!sig)"Ne décrivez pas cet effet comme s’il était établi. Vous pouvez donner les écarts observés avec leurs intervalles." else
    c("Regardez dans les suivis univariés sur quelles VD les modalités diffèrent, et dans quel sens.",
      sprintf("Dans Comparaisons simples, comparez les modalités de %s pour chaque modalité de %s.",n[1],n[2]),
      sprintf("Dans Décomposition, examinez %s × %s pour chaque modalité de %s.",n[1],n[2],n[length(n)]))[length(f)]),
  rapport(if(sig)sprintf("%s était significati%s, %s.",sub("^l","L",nomEffet(k,a$noms)),if(length(f)>1)"ve" else "f",sub("V =","trace de Pillai V =",statPillai(z))) else
    sprintf("Les données ne permettaient pas de conclure à %s, %s.",if(length(f)>1)paste("une interaction",lib(k,a$noms)) else paste("un effet de",lib(k,a$noms)),sub("V =","trace de Pillai V =",statPillai(z)))))
}

# ---- Interprétation de chaque carte ---------------------------------------
lireMoy <- function(a){
 vd <- colnames(a$Y); p <- length(vd); lab <- groupes(a$cells)
 bas <- apply(a$M,2,which.min); haut <- apply(a$M,2,which.max)
 m <- function(i,j)nb(a$M[i,j],decimales(a,j))
 J <- seq_len(p)
 multi <- vapply(J,function(j)sum(vapply(a$cells,function(f)f[bas[j]]!=f[haut[j]],logical(1)))>1,logical(1))
 tagList(
  p("Voici, pour chaque VD, la cellule qui a la moyenne la plus basse et celle qui a la plus haute."),
  tabAide(data.frame(VD=vd,"Plus basse"=vapply(J,function(j)paste0(m(bas[j],j)," · ",lab[bas[j]]),character(1)),"Plus haute"=vapply(J,function(j)paste0(m(haut[j],j)," · ",lab[haut[j]]),character(1)),
    Écart=vapply(J,function(j)nb(a$M[haut[j],j]-a$M[bas[j],j],decimales(a,j)),character(1)),check.names=FALSE)),
  p(if(length(unique(haut))==1)sprintf("La même cellule arrive en tête sur toutes les VD : %s.",lab[haut[1]]) else "La cellule en tête n’est pas la même pour toutes les VD.",
    if(length(unique(bas))==1)sprintf(" La même cellule arrive aussi en dernier partout : %s.",lab[bas[1]]) else (if(length(unique(haut))==1)" La cellule la plus basse, elle, change d’une VD à l’autre." else " La cellule la plus basse change aussi d’une VD à l’autre.")),
  if(any(multi))gras("Prudence.",sprintf("Pour %s, ces deux cellules diffèrent sur plusieurs facteurs à la fois. Leur écart ne peut pas être attribué à un seul d’entre eux.",enumere(vd[multi]))),
  rapport(paste(vapply(premiers(p),function(j)sprintf("%s %s allaient de %s%s (%s) à %s%s (%s).",if(j==1)"Les moyennes de" else "Celles de",vd[j],m(bas[j],j),unite(a),lab[bas[j]],m(haut[j],j),unite(a),lab[haut[j]]),character(1)),collapse=" ")),suiteVD(p))
}
lireMarg <- function(a,k){
 fac <- facteurs(k); vd <- colnames(a$Y); p <- length(vd); J <- seq_len(p)
 m <- marges(a,fac); lab <- groupes(m$g)
 v <- function(i,j)nb(m$M[i,j],decimales(a,j))
 bas <- apply(m$M,2,which.min); haut <- apply(m$M,2,which.max)
 et <- function(j)nb(m$M[haut[j],j]-m$M[bas[j],j],decimales(a,j))
 dif <- sweep(abs(m$M-m$brut),2,vapply(J,function(j)ecartType(a,j),numeric(1)),"/"); ix <- arrayInd(which.max(dif),dim(dif))
 tagList(
  p(sprintf("Pour %s, voici les moyennes à poids égaux les plus éloignées.",lib(k,a$noms))),
  tabAide(data.frame(VD=vd,"Plus basse"=vapply(J,function(j)paste0(v(bas[j],j)," · ",lab[bas[j]]),character(1)),"Plus haute"=vapply(J,function(j)paste0(v(haut[j],j)," · ",lab[haut[j]]),character(1)),Écart=vapply(J,et,character(1)),check.names=FALSE)),
  if(length(fac)==1)p(if(length(unique(haut))==1)sprintf("%s arrive en tête sur toutes les VD.",lab[haut[1]]) else "La modalité en tête n’est pas la même pour toutes les VD. Une moyenne des VD cacherait cette différence."),
  if(length(fac)<ncol(a$g))p(if(a$equilibre)"Toutes les cellules ont le même effectif. La moyenne à poids égaux et la moyenne brute coïncident donc." else
    sprintf("Les effectifs sont inégaux. C’est pour %s (%s) que les deux calculs s’éloignent le plus : %s à poids égaux, %s en moyenne brute.",vd[ix[2]],lab[ix[1]],v(ix[1],ix[2]),nb(m$brut[ix],decimales(a,ix[2])))),
  if(length(fac)==ncol(a$g))p("L’effet choisi réunit tous les facteurs. Ces moyennes sont donc simplement celles des cellules."),
  if(moyennesEffet(a,k)$ajustees)gras("Type II.","Le test choisi ne compare pas ces moyennes, mais celles des colonnes « (type II) ». Donnez ces dernières si vous rapportez ce test."),
  prudenceInteraction(a,k),
  rapport(sprintf("%s, ",if(length(fac)==ncol(a$g))"Dans les cellules du plan" else paste("En moyenne sur",enumere(nomme(setdiff(names(a$g),fac),a$noms)))),
    paste(vapply(premiers(p),function(j)sprintf("%s allait de %s%s (%s) à %s%s (%s)",vd[j],v(bas[j],j),unite(a),lab[bas[j]],v(haut[j],j),unite(a),lab[haut[j]]),character(1)),collapse=" ; "),"."),suiteVD(p))
}
lireRaw <- function(a){
 vd <- colnames(a$Y); J <- seq_along(vd)
 tagList(
  p(sprintf("Le tableau complet compte %d lignes, réparties dans %d cellules (%s). Chaque ligne réunit %d mesures.",nrow(a$Y),nlevels(a$cell),effectifs(a),length(vd))),
  gras("Un exemple, la ligne 1.",sprintf("Elle appartient à la cellule %s.",a$cell[1])),
  tabAide(data.frame(VD=vd,"Valeur observée"=vapply(J,function(j)nb(a$Y[1,j],decimales(a,j)),character(1)),"Moyenne de sa cellule"=vapply(J,function(j)nb(a$Y[1,j]-a$R[1,j],decimales(a,j)),character(1)),"Écart (résidu)"=vapply(J,function(j)signe(a$R[1,j],decimales(a,j)),character(1)),check.names=FALSE)),
  p("Un écart positif place cette ligne au-dessus de la moyenne de son groupe, un écart négatif au-dessous. Avec toutes les lignes, ces écarts donnent la variation résiduelle."),
  rapport(sprintf("L’analyse portait sur %d observations réparties dans %d cellules (%s).",nrow(a$Y),nlevels(a$cell),effectifs(a)),
   if(length(a$exclus)&&a$exclus>0)if(a$exclus>1)sprintf(" %d lignes incomplètes ont été exclues.",a$exclus) else " Une ligne incomplète a été exclue.",
   if(length(a$retires)&&a$retires>0)sprintf(" %d participants ayant abandonné n’ont pas été inclus.",a$retires)))
}
lireProfils <- function(a,horizontal,ligne){
 x <- c(horizontal,ligne)
 req(length(unique(x))==2,all(x%in%names(a$g)))
 f <- paste(sort(x),collapse=":"); e <- ecarts(a,x); vd <- colnames(a$Y); p <- length(vd)
 z <- pillaiDe(a,f); sup <- interactionsContenant(a,f)
 tagList(
  p(sprintf("Le tableau donne l’écart %s, pour chaque modalité de %s.",e$nom,e$contexte)),
  tableEcarts(a,e),noteDixieme(),
  if(a$niveaux[[x[1]]]>2)p(sprintf("Seules la première et la dernière modalité de %s sont comparées ici. Regardez aussi les modalités intermédiaires sur le graphique.",nomme(x[1],a$noms))),
  gras("Le test de l’interaction.",sprintf("%s : %s. ",lib(f,a$noms),ptexte(z$p)),if(z$p<.05)sprintf("Ces écarts diffèrent plus que ce que le hasard produit d’ordinaire. Le test porte sur %s. Pour savoir laquelle est en cause, ouvrez Analyser → MANOVA et lisez les suivis univariés.",if(p==2)"les deux VD ensemble" else "toutes les VD ensemble") else
   "Les différences entre ces écarts peuvent venir du hasard. Ne décrivez pas une interaction d’après le seul graphique."),
  if(length(sup)){t <- pillaiDe(a,sup[1]);gras("Trois facteurs.",sprintf("Ces écarts sont des moyennes sur %s. Comparez les panneaux : une inversion peut disparaître dans la moyenne. Pour %s, %s.",nomme(setdiff(names(a$g),x),a$noms),lib(sup[1],a$noms),ptexte(t$p)))},
  rapport(sprintf("L’écart %s était de %s. ",e$nom,paste(vapply(premiers(p),function(j)direEcarts(a,e,j),character(1)),collapse=" ; ")),
   if(z$p<.05)sprintf("L’interaction %s était significative, %s.",lib(f,a$noms),statPillai(z)) else sprintf("Les données ne permettaient pas de conclure à une interaction %s, %s.",lib(f,a$noms),statPillai(z))),suiteVD(p))
}
lireBox <- function(a){
 b <- a$box; vd <- colnames(a$Y); p <- length(vd); J <- seq_len(p); lab <- groupes(a$cells)
 if(b$statut=="effectif")return(tagList(p(lectureBox(a)),p("La covariance d’une cellule ne peut pas être estimée correctement avec si peu d’observations. Réduisez le nombre de VD ou regroupez des modalités, si cela garde un sens."),
   rapport("Le test M de Box n’a pas été calculé, car certaines cellules contenaient trop peu d’observations.")))
 if(b$statut=="singulier")return(tagList(p(lectureBox(a)),p("Une VD qui ne varie pas dans une cellule, ou qui se calcule à partir des autres, empêche ce calcul. Vérifiez la saisie. Demandez-vous aussi si la mesure a atteint son maximum ou son minimum dans ce groupe."),
   rapport("Le test M de Box n’a pas pu être calculé, car la matrice de covariance d’au moins une cellule était singulière.")))
 S <- sqrt(rowsum(a$R^2,a$id)/(a$n-1))
 bas <- apply(S,2,which.min); haut <- apply(S,2,which.max)
 d <- distances(a); i <- which.max(d); attendu <- qchisq(max(ppoints(length(d))),p)
 s <- function(i,j)paste0(nb(S[i,j],decimales(a,j))," · ",lab[i])
 petites <- if(!a$equilibre&&b$p.value<.001) cor(rowMeans(sweep(S^2,2,diag(a$E)/a$df,"/")),a$n) else 0
 tagList(
  gras("Les covariances.",lectureBox(a)),
  p("Voici les cellules où chaque VD varie le moins et le plus, d’après leur écart type."),
  tabAide(data.frame(VD=vd,"Écart type le plus petit"=vapply(J,function(j)s(bas[j],j),character(1)),"Écart type le plus grand"=vapply(J,function(j)s(haut[j],j),character(1)),Rapport=vapply(J,function(j)nb(S[haut[j],j]/S[bas[j],j],2),character(1)),check.names=FALSE)),
  p("Un rapport proche de 1 indique des dispersions semblables."),
  if(!b$fiable)p("Pour un diagnostic utile, il faudrait davantage d’observations par cellule ou moins de VD.") else if(b$p.value<.001)p("Les cellules peuvent différer par leurs dispersions, par les liens entre leurs VD, ou par les deux. Quelques observations extrêmes suffisent parfois à produire ce résultat.") else p("Ce résultat reste compatible avec de petites différences entre les cellules, surtout si elles contiennent peu d’observations."),
  if(petites< -.3)gras("Prudence.","Les plus petites cellules sont ici les plus dispersées. Les tests risquent d’être trop permissifs, c’est-à-dire de signaler trop souvent un effet.") else if(petites>.3)gras("Prudence.","Les plus grandes cellules sont ici les plus dispersées. Les tests risquent d’être trop sévères, c’est-à-dire de manquer des effets."),
  gras("Le graphique.",sprintf("La plus grande distance au carré vaut %s. Avec %d observations, on attendait environ %s pour le point le plus haut. Il s’agit de l’observation n° %d%s, dans la cellule %s. ",nb(d[i],1),length(d),nb(attendu,1),i,if(length(a$exclus)&&a$exclus>0)" (après retrait des lignes incomplètes)" else "",a$cell[i]),
   if(d[i]>1.5*attendu)"Ce profil est nettement plus éloigné que prévu. Vérifiez-le." else "Ce point n’a rien d’exceptionnel. Regardez surtout si l’ensemble des points suit la droite."),
  rapport(if(!b$fiable)"Les cellules étaient trop petites pour que le test M de Box soit fiable. Les covariances ont été examinées à partir des écarts types et des graphiques." else
   sprintf("Le test M de Box %shétérogénéité des covariances au seuil de 0,001, M = %s, F(%s, %s) = %s, %s.",if(b$p.value<.001)"signalait une " else "ne signalait pas d’",fr(b$M,2),fr(b$df1,0),fr(b$df2,0),fr(b$F,2),apa16(b$p.value))))
}
lireTypes <- function(a,k){
 if(a$equilibre)return(p("Les effectifs sont égaux. Les trois types donnent le même résultat."))
 z <- comparerTypes(a); i <- which(names(a$axes)==k); q <- unlist(z[i,-1]); d <- q<.05
 tagList(
  p(sprintf("Pour %s, voici la valeur p de Pillai selon le type.",lib(k,a$noms))),
  tabAide(data.frame(Type=c("I","II","III"),p=pfr(unname(q)),"Décision à 5 %"=ifelse(d,"Effet détecté","Effet non détecté"),check.names=FALSE)),
  p(if(length(unique(d))>1)"La décision change selon le type. Cet effet partage donc de la variation avec d’autres. Le choix du type doit venir de votre question, pas de ce tableau." else "La décision est la même avec les trois types. Le choix du type compte peu ici."),
  if(length(facteurs(k))==ncol(a$g))p("Cet effet réunit tous les facteurs. Les trois types donnent alors toujours la même valeur."),
  if(!is.null(avisTypeII(a,k)))p(avisTypeII(a,k)),
  rapport(sprintf("Les effectifs des cellules étant inégaux (de %d à %d), les effets ont été testés avec des sommes de carrés de type %s.",min(a$n),max(a$n),a$type)))
}
lireUni <- function(a,k){
 u <- a$axes[[k]]$uni; x <- facteurs(k); e <- ecarts(a,x); p <- nrow(u); q <- a$axes[[k]]$q; oui <- u$Holm<.05
 sens <- vapply(seq_len(p),function(j)if(ncol(e$D)>1)paste(paste0(colnames(e$D)," : ",signe(e$D[j,],decimales(a,j))),collapse=" ; ") else signe(e$D[j,1],decimales(a,j)),character(1))
 z <- data.frame(VD=u$VD,sens,"p ajustée"=pfr(u$Holm),"η² partiel"=nb(u$eta2_partiel,3),"À 5 %"=ifelse(oui,"Détecté","Non détecté"),check.names=FALSE)
 names(z)[2] <- if(length(x)==1)e$nom else if(length(x)==2)paste0("Écart ",e$nom,", selon ",e$contexte) else paste0("Interaction (",e$nom,") × (",e$nom2,"), selon ",e$contexte)
 detail <- function(j)sprintf("%s, F(%d, %d) = %s, %s, η² partiel = %s",u$VD[j],q,a$df,fr(u$F_obs[j],2),sub("^p ","p ajustée ",apa16(u$Holm[j])),nb(u$eta2_partiel[j],3))
 tagList(
  p(sprintf("Pour %s, voici le sens de l’effet sur chaque VD et la décision après correction de Holm.",lib(k,a$noms))),
  tabAide(z),
  if(length(x)>1)p(if(length(x)==2)"Une interaction apparaît quand les écarts d’une même ligne diffèrent." else "Une interaction triple apparaît quand les valeurs d’une même ligne diffèrent."),
  if(any(a$niveaux[x]>2))p("Seules la première et la dernière modalité sont comparées dans ce tableau. Le test, lui, porte sur toutes les modalités."),
  p(if(all(oui))"L’effet est détecté sur toutes les VD." else if(any(oui))sprintf("L’effet est détecté pour %s, mais pas pour %s. Cela ne prouve pas qu’il diffère d’une VD à l’autre.",enumere(u$VD[oui]),enumere(u$VD[!oui])) else
    paste0("Aucune VD n’atteint le seuil de 5 % après correction.",if(pillaiDe(a,k)$p<.05)" Le test multivarié détecte pourtant un effet : il tient alors à la combinaison des VD. Voyez l’onglet Dimensions." else "")),
  prudenceInteraction(a,k),
  rapport(if(any(oui))paste0("Après correction de Holm, ",nomEffet(k,a$noms)," était détecté",if(length(x)>1)"e"," pour ",paste(vapply(head(which(oui),3),detail,character(1)),collapse=" ; "),if(!all(oui))paste0(". ",if(length(x)>1)"Elle" else "Il"," n’était pas détecté",if(length(x)>1)"e"," pour ",paste(vapply(head(which(!oui),3),detail,character(1)),collapse=" ; ")),".") else
    paste0("Après correction de Holm, ",nomEffet(k,a$noms)," n’était détecté",if(length(x)>1)"e"," pour aucune VD prise séparément.")))
}
lireSimple <- function(a,focal){
 z <- simples(a,focal); vd <- colnames(a$Y); p <- length(vd); J <- seq_len(p)
 autres <- setdiff(names(a$cells),focal); ctx <- interaction(a$cells[autres],sep=" · ")
 delta <- t(vapply(seq_len(nrow(z)),function(r){
   l <- levels(a$cells[[focal]])
   v <- combn(l,2,simplify=FALSE); v <- v[[match(z$Contraste[r],vapply(v,function(u)paste(u[2],"−",u[1]),character(1)))]]
   i <- vapply(v,function(u)which(ctx==z$Contexte[r]&a$cells[[focal]]==u),integer(1))
   a$M[i[2],]-a$M[i[1],]},numeric(p)))
 dd <- vapply(J,function(j)signe(delta[,j],decimales(a,j)),character(nrow(z))); dim(dd) <- c(nrow(z),p)
 o <- head(order(z$p),6); oui <- z$Holm<.05; n <- sum(oui)
 t <- data.frame(Contexte=z$Contexte[o],Contraste=z$Contraste[o]); for(j in J)t[[vd[j]]] <- dd[o,j]
 t[["p ajustée"]] <- pfr(z$Holm[o]); t[["À 5 %"]] <- ifelse(oui[o],"Diffèrent","Non concluant")
 i <- o[1]; nomc <- enumere(nomme(autres,a$noms))
 r1 <- which(ctx==z$Contexte[i])[1]; ici <- enumere(vapply(autres,function(f)modalite(f,as.character(a$cells[[f]][r1]),a$noms),character(1)))
 tagList(
  p(if(n==0)sprintf("Pour %s, aucune des %d comparaisons n’atteint le seuil de 5 %% après correction de Holm.",a$noms[[focal]],nrow(z)) else sprintf("Pour %s, %s sur %d %s le seuil de 5 %% après correction de Holm.",a$noms[[focal]],pluriel(n,"comparaison","comparaisons"),nrow(z),if(n>1)"franchissent" else "franchit")),
  p(sprintf("Le contexte indique la modalité de %s. ",nomc),if(nrow(z)>6)"Voici les six comparaisons aux plus petites valeurs p, avec l’écart observé sur chaque VD." else "Voici chaque comparaison, avec l’écart observé sur chaque VD."),
  tabAide(t),
  p("Un écart positif signifie que la modalité nommée en premier a la moyenne la plus élevée. Le test porte sur toutes les VD à la fois, et non sur chacune."),
  if(n>0&&n<nrow(z))gras("Prudence.","Une comparaison qui franchit le seuil et une autre qui ne le franchit pas ne prouvent pas que les deux écarts diffèrent. C’est le rôle du test de l’interaction."),
  rapport(if(n)sprintf("Pour %s, le contraste %s était significatif sur l’ensemble des VD, T² = %s, F(%d, %d) = %s, %s. Les écarts étaient de %s.",ici,z$Contraste[i],fr(z$T2[i],2),z$ddl1[i],z$ddl2[i],fr(z$F_obs[i],2),sub("^p ","p ajustée ",apa16(z$Holm[i])),
     enumere(vapply(premiers(p),function(j)paste0(mesure(a,delta[i,j],decimales(a,j))," pour ",vd[j]),character(1)))) else sprintf("Après correction de Holm, aucune comparaison entre les modalités de %s n’était significative.",a$noms[[focal]])),if(n)suiteVD(p))
}
lireRacines <- function(a,k){
 x <- a$axes[[k]]; l <- x$lambda; r <- sqrt(l/(1+l)); z <- pillaiDe(a,k); fac <- facteurs(k)
 # Position des groupes sur chaque axe, sans les résidus.
 pos <- x$scores-a$R%*%x$a; g <- groupes(a$g[fac]); u <- !duplicated(g)
 bouts <- function(j){v <- pos[u,j]; h <- g[u]; tol <- 1e-6*max(1,abs(v)); if(diff(range(v))<tol)return(NULL)
   list(haut=sort(h[v>max(v)-tol]),bas=sort(h[v<min(v)+tol]),ecart=diff(range(v)))}
 axe <- function(j){b <- bouts(j); s <- x$structure[,j]; o <- order(-abs(s)); o <- o[abs(s[o])>=.3|seq_along(o)==1]
   gras(paste0("Axe ",j,"."),if(length(l)>1&&sum(l)>0)sprintf("Il représente %s de la séparation. ",pc(l[j]/sum(l))),sprintf("Sa corrélation canonique vaut %s. ",ch(r[j])),
     if(!is.null(b))sprintf("Il oppose %s à %s. ",enumere(head(b$haut,4)),enumere(head(b$bas,4))),
     sprintf("Il est surtout lié à %s.",enumere(sprintf("%s (r = %s)",names(s)[o],ch(s[o])))))}
 s <- x$structure[,1]; i <- which.max(abs(s))
 tagList(
  p(sprintf("Pour %s, il y a %s.",lib(k,a$noms),pluriel(length(l),"dimension possible","dimensions possibles"))),
  if(z$p>=.05)gras("Prudence.",sprintf("Pillai ne détecte pas cet effet (%s). Les axes décrivent alors surtout les fluctuations de l’échantillon. Ne leur donnez pas de nom.",ptexte(z$p))),
  if(sum(l)>0)lapply(seq_along(l)[seq_len(min(3,length(l)))],axe) else p("Aucune séparation n’est mesurable."),
  if(length(l)==1)p("La part de 100 % vient seulement du fait qu’il n’y a qu’une dimension. Elle ne dit rien de la force de l’effet.") else p("L’app ne teste pas chaque axe séparément. Méfiez-vous des derniers axes, dont la part est souvent très faible."),
  p("Les losanges montrent l’effet choisi seul. Pour voir les moyennes observées, retournez à Explorer → Données."),
  if(z$p<.05)rapport(if(length(l)==1)sprintf("L’effet s’exprimait sur une seule dimension (corrélation canonique = %s), ",ch(r[1])) else sprintf("La première dimension représentait %s de la séparation (corrélation canonique = %s). Elle était ",pc(l[1]/sum(l)),ch(r[1])),
    sprintf("surtout liée à %s (r = %s).",names(s)[i],ch(s[i]))))
}
lireStructure <- function(a,k){
 x <- a$axes[[k]]; vd <- colnames(a$Y); z <- pillaiDe(a,k)
 dire <- function(i,s)enumere(sprintf("%s (r = %s)",vd[i],ch(s[i])))
 axe <- function(j){
   s <- x$structure[,j]; o <- order(-abs(s)); f <- o[abs(s[o])>=.3]; w <- x$a[,j]; contre <- which(s*w<0&abs(s)>=.1)
   if(!length(f))return(gras(paste0("Axe ",j,"."),"Aucune VD n’a de corrélation supérieure à 0,30 en valeur absolue. Cet axe est difficile à nommer."))
   po <- f[s[f]>0]; ne <- f[s[f]<0]; faibles <- setdiff(o,f)
   gras(paste0("Axe ",j,"."),"Un score élevé accompagne ",
     if(length(po))paste0("des valeurs élevées de ",dire(po,s)),if(length(po)&&length(ne))" et ",if(length(ne))paste0("des valeurs basses de ",dire(ne,s)),". ",
     if(length(faibles))sprintf("%s %s peu à cet axe. ",enumere(vd[faibles]),if(length(faibles)>1)"participent" else "participe"),
     if(length(contre))sprintf("Pour %s, le poids et la corrélation sont de signes contraires. Cela vient des liens entre les VD. Fiez-vous à la corrélation pour nommer l’axe.",enumere(vd[contre])))
 }
 s <- x$structure[,1]; f <- order(-abs(s)); f <- f[abs(s[f])>=.3|seq_along(f)==1]
 tagList(
  if(z$p>=.05)gras("Prudence.",sprintf("Pillai ne détecte pas l’effet %s (%s). Ne cherchez pas à nommer ces axes.",lib(k,a$noms),ptexte(z$p))),
  lapply(seq_len(min(3,ncol(x$structure))),axe),
  p("Pour trouver un nom, demandez-vous ce que les VD les plus corrélées ont en commun. Si leurs signes s’opposent, l’axe décrit plutôt un contraste entre elles."),
  if(z$p<.05)rapport(sprintf("La première dimension de l’effet %s était surtout associée à %s.",lib(k,a$noms),dire(f,s))))
}
# ---- Décomposition --------------------------------------------------------
lireGlobalD <- function(a,d){
 o <- d$omnibus; sig <- o$p<.05; t <- titreD(d,a$noms); vd <- colnames(a$Y); p <- length(vd)
 deux <- all(vapply(d$cells[d$vary],nlevels,integer(1))==2)
 stat <- sprintf("V = %s, F(%s, %s) = %s, %s",nb(o$Pillai,3),fr(o$ddl1,0),fr(o$ddl2,0),fr(o$F_approx,2),apa16(o$p))
 tagList(
  gras("La question posée.",t,"."),
  gras("La réponse.",sprintf("%s, avec V = %s. ",ptexte(o$p),ch(o$Pillai)),if(sig)"Au seuil de 5 %, le test détecte une différence sur l’ensemble des VD." else "Au seuil de 5 %, les données ne permettent pas de conclure. Un effet plus faible reste possible."),
  gras("Le sens.",if(!deux)"Pour la paire choisie plus bas, l’écart vaut " else "L’écart vaut ",paste0(enumere(vapply(seq_len(p),function(j)paste0(mesure(a,d$detail$Estimation[j],decimales(a,j))," pour ",vd[j]),character(1))),"."),
    if(length(d$vary)>1)" Il s’agit d’une différence entre des écarts, et non d’une différence entre deux moyennes."),
  if(!deux)p("Le test global couvre toutes les modalités. Une autre paire peut donc expliquer le résultat."),
  if(length(d$fixed))p("Les moyennes viennent du contexte fixé. La variation résiduelle, elle, est estimée avec toutes les cellules du plan."),
  p(c(if(length(d$fixed))"Changez maintenant le contexte et comparez les écarts." else "Choisissez ensuite une question qui contient « selon ». Vous verrez si cet écart change d’un contexte à l’autre.","Fixez ensuite le second facteur pour voir d’où vient cette différence.","Reprenez l’interaction de deux facteurs dans chaque modalité du troisième.")[length(d$vary)]),
  rapport(if(sig)sprintf("Le test multivarié (%s) était significatif, %s.",t,stat) else sprintf("Le test multivarié (%s) n’était pas significatif, %s.",t,stat)))
}
lireCalcul <- function(a,d,j){
 tab <- calculD(d,j,a$noms); vd <- colnames(a$Y); q <- length(d$vary); r <- d$detail$Estimation; dj <- decimales(a,j)
 e1 <- tab[tab$Étape==1,]; der <- tail(tab,1)
 noms1 <- strsplit(e1$Différence[1]," − ",fixed=TRUE)[[1]]
 phrase <- if(q==1)(if(abs(r[j])<1e-9)sprintf("Pour %s, les deux moyennes sont égales.",vd[j]) else sprintf("Pour %s, la moyenne est plus élevée avec « %s » qu’avec « %s ». L’écart est de %s.",vd[j],if(r[j]>0)noms1[1] else noms1[2],if(r[j]>0)noms1[2] else noms1[1],mesure(a,abs(r[j]),dj,FALSE))) else
  if(q==2)sprintf("Pour %s, l’écart %s vaut %s. La différence entre ces deux valeurs est de %s : c’est l’interaction.",vd[j],e1$Différence[1],enumere(paste0(signe(e1$Résultat,dj)," (",sub("^.* = ","",e1$Contexte),")")),mesure(a,r[j],dj)) else
  {e2 <- tab[tab$Étape==2,];sprintf("Pour %s, l’interaction double vaut %s. La différence entre ces deux valeurs est de %s : c’est l’interaction triple.",vd[j],enumere(paste0(signe(e2$Résultat,dj)," (",sub("^.* = ","",e2$Contexte),")")),mesure(a,r[j],dj))}
 tagList(
  gras("En mots.",phrase),
  p(sprintf("Le calcul utilise %d cellules sur %d. La dernière ligne se lit : %s = %s.",sum(d$w!=0),length(d$w),der$Calcul,ch(der$Résultat))),
  gras("Les autres VD.",paste0("Le même contraste donne ",enumere(vapply(setdiff(seq_along(vd),j),function(i)paste0(mesure(a,r[i],decimales(a,i))," pour ",vd[i]),character(1))),"."),
   if(length(unique(sign(r)))==1)(if(length(vd)==2)" Les deux VD vont dans le même sens." else " Toutes les VD vont dans le même sens.") else " Les VD ne vont pas toutes dans le même sens."),
  p("Inverser une seule soustraction change le signe de tous ces nombres. Le test T², lui, ne change pas."),
  rapport(phrase))
}
lireHot <- function(a,d){
 z <- d$detail; vd <- colnames(a$Y); p <- length(vd); J <- seq_len(p); c0 <- d$contrast
 v <- function(x,j,s=TRUE)(if(s)signe else nb)(x,decimales(a,j))
 exclu <- z$Borne_inf*z$Borne_sup>0
 ic <- function(j)sprintf("[%s ; %s]",v(z$Borne_inf[j],j,FALSE),v(z$Borne_sup[j],j,FALSE))
 deux <- all(vapply(d$cells[d$vary],nlevels,integer(1))==2)
 nomc <- paste(vapply(d$vary,function(i){l <- levels(d$cells[[i]]);k <- d$paires[[i]];paste(l[k[2]],"−",l[k[1]])},character(1)),collapse=", puis ")
 tagList(
  p(sprintf("Le contraste étudié est %s.",nomc)),
  tabAide(data.frame(VD=vd,Écart=vapply(J,function(j)v(z$Estimation[j],j),character(1)),"IC à 95 %"=vapply(J,ic,character(1)),Lecture=ifelse(exclu,ifelse(z$Estimation>0,"Écart positif, zéro exclu","Écart négatif, zéro exclu"),"Zéro reste possible"),check.names=FALSE)),
  gras("Le test sur toutes les VD.",sprintf("%s. ",ptexte(c0$p)),if(c0$p<.05)"L’ensemble des écarts se distingue de zéro au seuil de 5 %." else "On ne peut pas conclure à un écart d’ensemble au seuil de 5 %.",
   if(c0$p<.05&&!any(exclu))" Aucune VD ne suffit pourtant à elle seule : c’est leur combinaison qui compte." else if(c0$p>=.05&&any(exclu))" Un intervalle qui exclut zéro ne suffit donc pas pour conclure sur l’ensemble." else ""),
  if(length(d$vary)>1)p("Ce contraste est une différence entre des écarts. Un signe positif veut dire que l’écart augmente, pas que la moyenne est plus élevée."),
  if(identical(a$origine,"fictives"))gras("Est-ce utile ?",sprintf("L’équipe avait fixé l’écart utile à %d points. ",utile),paste(vapply(J,function(j)paste0(vd[j]," : ",sousPhrase(sub(" donc","",lireEcart(z$Borne_inf[j],z$Borne_sup[j])))),character(1)),collapse=" ")) else
   p("Comparez les limites de chaque intervalle au plus petit écart que vous jugez utile. Ce seuil vient du domaine étudié, pas de la statistique."),
  if(!deux)p("Cette paire couvre seulement une partie de l’hypothèse globale. D’autres modalités peuvent expliquer le résultat d’ensemble."),
  rapport(sprintf("Le contraste %s (%s) était estimé à %s. Test conjoint : T² = %s, F(%d, %d) = %s, %s.",nomc,titreD(d,a$noms),
    paste(vapply(premiers(p),function(j)paste0(mesure(a,z$Estimation[j],decimales(a,j))," pour ",vd[j],", IC à 95 % ",ic(j)),character(1)),collapse=" ; "),fr(c0$T2,2),c0$ddl1,c0$ddl2,fr(c0$F_obs,2),apa16(c0$p))),suiteVD(p))
}

# ---- Assemblage de la fenêtre ---------------------------------------------
# Espaces insécables : la ponctuation double et les unités ne passent pas seules
# à la ligne.
insecables <- function(x){
  h <- as.character(tagList(x))
  h <- gsub(" ([:;?!»%])","\u00a0\\1",h); h <- gsub("« ","«\u00a0",h,fixed=TRUE)
  h <- gsub("(?<=[0-9)]) ([−+/×]) (?=[0-9(])","\u00a0\\1\u00a0",h,perl=TRUE)
  h <- gsub(" (=|&lt;) ","\u00a0\\1\u00a0",h); h <- gsub("(F\\([0-9]+), ","\\1,\u00a0",h)
  HTML(h)
}
voletComprendre <- function(z) tagList(
  p(class="question",z$question),p(z$texte),
  div(class="exemple",p(strong("Un petit exemple")),if(is.character(z$exemple))p(z$exemple) else z$exemple),
  if(!is.null(z$plus))tags$details(tags$summary("Pour aller plus loin"),z$plus))
voletEcran <- function(z) tags$dl(class="ecran",lapply(names(z$ecran),function(n)tagList(tags$dt(n),tags$dd(z$ecran[[n]]))))
lienChapitre <- function(n){
  x <- chapitresManuel[[as.character(n)]]; t <- sprintf("Chapitre %s · %s",n,x[1])
  lien <- lienManuel(t,paste0("chapitres/",x[2],".html"))
  if(is.null(lien)) t else lien
}
voletAttention <- function(z) tagList(
  div(class="piege",p(strong("L’erreur la plus fréquente")),p(z$erreur[1])),
  if(length(z$erreur)>1)tagList(p(strong("À retenir aussi")),tags$ul(lapply(z$erreur[-1],tags$li))),
  p(strong("Étape suivante")),p(z$suite),
  p(strong("Dans le manuel")),tags$ul(lapply(z$chapitres,function(n)tags$li(lienChapitre(n)))))
fenetreAide <- function(z,interpretation) modalDialog(title=z$titre,easyClose=TRUE,footer=modalButton("Fermer"),size="l",
  div(class="lecture-aide",tabsetPanel(
    tabPanel("Comprendre",insecables(voletComprendre(z))),
    tabPanel("Lire l’écran",insecables(voletEcran(z))),
    tabPanel("Interpréter",insecables(tagList(p(class="help-block","Ce volet commente les résultats affichés en ce moment."),interpretation))),
    tabPanel("Attention",insecables(voletAttention(z))))))

aider <- function(input,session,o,focus,ex,param,module14){
 lire <- function(id){
   if(id%in%c("geo","dec","ecart","rep"))return(lecture14(id,module14,input,focus,o))
   a <- o()
   switch(id,
    moy=lireMoy(a),marg=lireMarg(a,focus()),raw=lireRaw(a),
    profils=lireProfils(a,input$horizontal,input$ligne),
    box=lireBox(a),corr=lectureCorr(a,if(input$source=="sim")input$rho else NULL),
    tests=lectureTest(a,focus()),types=lireTypes(a,focus()),uni=lireUni(a,focus()),
    simple={req(input$focal%in%names(a$g));lireSimple(a,input$focal)},
    racines=lireRacines(a,focus()),structure=lireStructure(a,focus()),
    globalD=lireGlobalD(a,ex$d()),calcul=lireCalcul(a,ex$d(),ex$j()),hot=lireHot(a,ex$d()))
 }
 for(n in names(notices)) local({
   id <- n
   observeEvent(input[[paste0("info_",id)]],{
     txt <- tryCatch(lire(id),shiny.silent.error=function(e)p("Terminez la sélection du plan pour obtenir une interprétation."))
     showModal(fenetreAide(notices[[id]],txt))
   },ignoreInit=TRUE)
 })
}
