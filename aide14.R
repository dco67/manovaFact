# Volet « Interpréter » des onglets Géométrie et Population et puissance.
# Les textes fixes se trouvent dans aide_textes.R.
lecture14 <- function(id,x,input,focus,o){
 if(id=="geo")return(lireGeo(x$geo(),o()))
 if(input$source!="sim")return(p("Choisissez Simulation dans le panneau de gauche. Avec des données réelles, la population est inconnue."))
 if(id=="rep"){
   z <- x$actuel()
   if(is.null(z))return(p("Cliquez d’abord sur « Répéter le plan », puis ouvrez de nouveau cette aide. Si vous venez de changer un réglage, il faut relancer les répétitions."))
   return(lireRep(z,lib(focus()),input$n,o()$equilibre))
 }
 if(!isTRUE(input$reveler))return(p("Prenez d’abord vos décisions. Cochez ensuite « Révéler la population et les erreurs », puis ouvrez de nouveau cette aide."))
 if(id=="dec")lireDec(x$dec(),lib(focus())) else lireEcartsPop(x$tabm(),input$pvd,o())
}
lireGeo <- function(d,a){
 z <- d$z[d$z$visible,,drop=FALSE]; lab <- groupes(a$cells); s <- vapply(d$vars,function(v)ecartType(a,match(v,colnames(a$Y))),numeric(1))
 dx <- decimales(a,match(d$vars[1],colnames(a$Y))); dy <- decimales(a,match(d$vars[2],colnames(a$Y)))
 long <- (z$DX/s[1])^2+(z$DY/s[2])^2; i <- which.max(long); nom <- lib(d$eff,d$noms)
 if(max(long)<1e-16)return(p(sprintf("Pour %s, les flèches sont de longueur nulle sur ces deux VD.",nom)))
 egales <- sum(long>max(long)*(1-1e-6))
 tagList(
  gras(if(egales>1)"Les flèches." else "La plus longue flèche.",sprintf(paste(if(egales==nrow(z)&&egales>1)"Elles ont toutes la même longueur. Prenez la cellule %d (%s)." else if(egales>1)"Les plus longues sont à égalité. Prenez la cellule %d (%s)." else "C’est celle de la cellule %d (%s).",
    "%s la déplace de %s sur %s et de %s sur %s."),z$Cellule[i],lab[z$Cellule[i]],sub("^l","L",nomEffet(d$eff,d$noms)),mesure(a,z$DX[i],dx),d$vars[1],mesure(a,z$DY[i],dy),d$vars[2])),
  gras("Le sens.",if(min(abs(z$DX[i]/s[1]),abs(z$DY[i]/s[2]))<.05)"Le déplacement se fait surtout le long d’un seul axe. L’effet concerne donc surtout une des deux VD." else if(z$DX[i]*z$DY[i]>0)"Les deux VD bougent dans le même sens. La flèche suit une diagonale montante." else "Les deux VD bougent en sens opposés. La flèche suit une diagonale descendante."),
  p("Dans l’ensemble du plan, les déplacements d’un effet s’annulent : si des cellules montent, d’autres descendent d’autant."),
  p(if(d$actif)"Décochez cet effet. Chaque centre revient au point de départ de sa flèche." else "Cet effet est décoché. Cochez-le pour ajouter ces déplacements aux centres."),
  if(!d$pop){t <- pillaiDe(a,d$eff);p(sprintf("Ces flèches décrivent l’échantillon. Le test de Pillai, sur toutes les VD, donne %s. %s",ptexte(t$p),if(t$p<.05)"L’effet est détecté au seuil de 5 %." else "Des flèches visibles peuvent donc venir du hasard."))} else p("Ces flèches décrivent la population simulée. Elles ne changent pas quand vous tirez un nouvel échantillon."),
  rapport(sprintf("Dans la cellule %s, la contribution de %s était de %s pour %s et de %s pour %s.",lab[z$Cellule[i]],nomEffet(d$eff,d$noms),mesure(a,z$DX[i],dx),d$vars[1],mesure(a,z$DY[i],dy),d$vars[2])))
}
lireDec <- function(t,nom){
 u <- t[t$Effet==nom,]; n1 <- sum(t$Bilan=="Erreur de type I"); n2 <- sum(t$Bilan=="Erreur de type II"); bon <- nrow(t)-n1-n2
 dire <- function(b)paste(t$Effet[t$Bilan==b],collapse=", ")
 ponderee <- u$Population=="Hypothèse pondérée fausse"
 tagList(
  gras("L’effet choisi.",sprintf("%s · amplitude %s, %s. Le test %s. Bilan : %s.",u$Effet,nb(u$Amplitude,2),ptexte(u$p),if(u$p<.05)"rejette l’hypothèse nulle" else "ne la rejette pas",sousPhrase(u$Bilan))),
  p(switch(u$Bilan,
   "Erreur de type I"="L’effet n’existe pas dans la population. Le hasard de l’échantillon a pourtant produit un rejet. Avec un seuil de 5 %, cela arrive environ une fois sur vingt.",
   "Erreur de type II"="L’effet existe dans la population, mais le test ne l’a pas détecté. Essayez de doubler n par cellule sans changer l’amplitude.",
   "Détection correcte"=if(ponderee)"L’amplitude de cet effet est nulle. Mais, avec des effectifs inégaux, le type II compare des moyennes pondérées, et celles-ci diffèrent réellement à cause d’une interaction. Le type III n’a pas ce comportement." else "Le test a repéré un effet réel. Sa valeur p ne mesure pas l’importance pratique de cet effet.",
   "Non-rejet correct"="L’effet n’existe pas et le test ne signale rien. Seule la simulation permet de vérifier que cette décision est la bonne.")),
  gras("Tous les effets.",sprintf("Sur %d effets testés, %s.",nrow(t),pluriel(bon,"décision est correcte","décisions sont correctes")),
   if(n1)sprintf(" Erreur de type I : %s.",dire("Erreur de type I")),if(n2)sprintf(" Erreur de type II : %s.",dire("Erreur de type II"))),
  rapport(sprintf("Dans cet échantillon simulé, le test de Pillai %s pour %s (amplitude %s, %s). C’était %s.",if(u$p<.05)"rejetait l’hypothèse nulle" else "ne rejetait pas l’hypothèse nulle",u$Effet,nb(u$Amplitude,2),apa16(u$p),
    switch(u$Bilan,"Erreur de type I"="une erreur de type I","Erreur de type II"="une erreur de type II","une décision correcte"))))
}
lireRep <- function(z,nom,n,egaux=TRUE){
 u <- z[z$Effet==nom,]; f <- u$Rejets/u$Tirages; ic <- as.numeric(binom.test(u$Rejets,u$Tirages)$conf.int); nul <- u$Type=="I"
 compte <- if(u$Erreurs==0)"aucune décision fausse" else pluriel(u$Erreurs,"décision fausse","décisions fausses")
 tagList(
  gras("L’effet choisi.",sprintf("Pour %s, le test rejette l’hypothèse nulle dans %s sur %d, soit %s.",u$Effet,pluriel(u$Rejets,"échantillon","échantillons"),u$Tirages,pc(f))),
  p(if(nul)paste0("Cet effet n’existe pas dans la population. Chaque rejet est donc une fausse alerte. L’intervalle à 95 % va de ",pc(ic[1])," à ",pc(ic[2]),". ",
     if(ic[1]>.05)"Il se situe entièrement au-dessus de 5 %. Le test se trompe plus souvent qu’annoncé : vérifiez les postulats que vous avez modifiés." else if(ic[2]<.05)"Il se situe entièrement au-dessous de 5 %. Le test est ici trop sévère." else "Il contient 5 % : rien n’indique que le test se trompe plus souvent qu’annoncé.") else
    paste0("Cet effet existe dans la population. Cette fréquence estime donc la puissance. L’intervalle à 95 % va de ",pc(ic[1])," à ",pc(ic[2]),". ",
     if(ic[2]<.8)"On vise souvent une puissance de 80 %. Ce plan n’y arrive pas : l’effet passe trop souvent inaperçu." else if(ic[1]>=.8)"Ce plan dépasse la puissance de 80 % que l’on vise souvent." else "L’intervalle contient 80 %, la puissance que l’on vise souvent. Augmentez le nombre de tirages pour trancher.")),
  gras("Les erreurs.",sprintf("On compte %s, de type %s.",compte,u$Type)),
  if(nrow(z)>1)gras("Les autres effets.",enumere(vapply(which(z$Effet!=nom),function(i)sprintf("%s : %s (%s)",z$Effet[i],z$Fréquence[i],if(z$Type[i]=="I")"fausses alertes" else "puissance"),character(1))),"."),
  rapport(sprintf("Sur %d échantillons simulés%s, %s était détecté %s fois, soit %s (IC à 95 %% : %s à %s). %s",u$Tirages,if(length(n)&&is.finite(n))sprintf(if(egaux)" (n = %d par cellule)" else " (cellules inégales, réglées à n = %d)",as.integer(n)) else "",paste("l’effet",u$Effet),fr(u$Rejets,0),pc(f),pc(ic[1]),pc(ic[2]),
    if(nul)"Cet effet étant nul, il s’agit d’une estimation du risque de type I." else "Il s’agit d’une estimation de la puissance.")))
}
lireEcartsPop <- function(t,vd,a){
 j <- match(vd,colnames(a$Y)); d <- decimales(a,j); lab <- groupes(a$cells); i <- which.max(abs(t$Écart)); oui <- sum(t$Couverture=="Oui"); rate <- which(t$Couverture=="Non")
 tagList(
  gras("Les intervalles.",sprintf("Pour %s, %d intervalles sur %d contiennent la vraie moyenne.",vd,oui,nrow(t)),
   if(length(rate))sprintf(" %s : %s%s. Ce n’est pas une anomalie : environ un intervalle sur vingt manque sa cible.",if(length(rate)>1)"Ceux qui la manquent" else "Celui qui la manque",enumere(head(lab[rate],4)),if(length(rate)>4)" et d’autres" else "") else " Un autre échantillon pourrait en manquer un ou plusieurs."),
  gras("Le plus grand écart.",sprintf("Dans la cellule %s, la vraie moyenne est %s et la moyenne observée %s, soit un écart de %s.",lab[i],nb(t$Population[i],d),nb(t$Estimation[i],d),signe(t$Écart[i],d))),
  p("Au prochain tirage, les croix resteront en place. Les points et les barres bougeront."),
  gras("La dispersion.",sprintf("L’écart type résiduel estimé de %s vaut %s. C’est lui, avec l’effectif de la cellule, qui fixe la longueur des barres.",vd,nb(ecartType(a,j),d))),
  rapport(sprintf("Dans cet échantillon simulé, %d intervalles de confiance à 95 %% sur %d contenaient la vraie moyenne de %s.",oui,nrow(t),vd)))
}
