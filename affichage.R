# ---------------------------------------------------------------------------
# Présentation des nombres, des tableaux et des graphiques.
# Virgule décimale partout, noms lisibles, valeurs p à quatre décimales.
# ---------------------------------------------------------------------------
# Le facteur 1 + 1e-11 arrondit 75,675 à 75,68, comme à la main. Sans lui, la
# représentation binaire du nombre donnerait 75,67.
fr <- function(x,d=2){
  z <- formatC(x*(1+1e-11),digits=d,format="f",decimal.mark=",")
  z <- sub("^-(0(,0+)?)$","\\1",trimws(z))
  ifelse(is.na(x),"",sub("^-","−",z))
}
ch <- function(x) fr(x,3)
pc <- function(x) paste0(fr(x*100,1)," %")
pfr <- function(x,borne=rep(FALSE,length(x))) ifelse(is.na(x),"",ifelse(x<.0001,ifelse(borne,"borne < 0,0001","< 0,0001"),ifelse(borne,paste("≥",fr(floor(x*1e4)/1e4,4)),fr(x,4))))
ptexte <- function(x) if(x<.0001) "p < 0,0001" else paste("p =",fr(x,4))
pluriel <- function(n,un,plusieurs) paste(n,if(n>1) plusieurs else un)
effectifs <- function(a) if(a$equilibre) paste(a$n[1],"par cellule") else paste("de",min(a$n),"à",max(a$n),"par cellule")
nomsColonnes <- c(F_approx="F",F_obs="F",ddl1="ddl effet",ddl2="ddl erreur",Holm="p ajustée (Holm)",
  eta2_partiel="η² partiel",eta2_multi="η² partiel multivarié",Borne_inf="IC 95 % inf.",Borne_sup="IC 95 % sup.",
  Part_pct="Part (%)",Correlation="Corrélation canonique",T2="T²",IC_inf="IC inf.",IC_sup="IC sup.",
  p_I="p · type I",p_II="p · type II",p_III="p · type III",DX="Contribution X",DY="Contribution Y")
titreColonne <- function(x,noms=NULL){
  if(!is.null(noms)&&x%in%names(noms)) return(unname(noms[x]))
  if(x%in%names(nomsColonnes)) return(unname(nomsColonnes[x]))
  x <- sub("^Poids_D([0-9])$","Poids · axe \\1",x)
  sub("^Corr_D([0-9])$","Structure · axe \\1",x)
}
formater <- function(v,nom){
  if(!is.numeric(v)) return(as.character(v))
  if(nom%in%c("p","Holm")||startsWith(nom,"p_")) return(pfr(v))
  u <- v[is.finite(v)]
  if(!length(u)||all(abs(u-round(u))<1e-9)) return(fr(v,0))
  if(nom%in%c("F_approx","F_obs","T2","Part_pct")) return(fr(v,2))
  if(nom%in%c("ddl1","ddl2")) return(fr(v,1))
  m <- max(abs(u))
  fr(v,if(m>=1000) 1 else if(m>=10) 2 else if(m<.01) 5 else 3)
}
# Tableau HTML. « noms » remplace A, B, C par les noms réels des facteurs.
# « donnees=TRUE » : les colonnes portent les noms choisis par l’utilisateur,
# qui ne doivent donc pas être interprétés (une VD peut s’appeler « p »).
tableau <- function(z,noms=NULL,accent=NULL,donnees=FALSE){
  if(is.null(z)||!nrow(z)) return(NULL)
  num <- vapply(z,is.numeric,logical(1))
  borne <- z$borne
  z$borne <- NULL; num <- num[names(num)!="borne"]
  tete <- vapply(seq_along(z),function(j)if(donnees&&(num[j]||!names(z)[j]%in%names(noms)))names(z)[j] else titreColonne(names(z)[j],noms),character(1))
  corps <- lapply(seq_along(z),function(j)if(!is.null(borne)&&names(z)[j]=="p")pfr(z[[j]],borne) else formater(z[[j]],if(donnees)"" else names(z)[j]))
  tags$table(class="table table-sm tableau",
    tags$thead(tags$tr(lapply(seq_along(tete),function(j)tags$th(scope="col",class=if(num[j])"num",tete[j])))),
    tags$tbody(lapply(seq_len(nrow(z)),function(i)tags$tr(class=if(i%in%accent)"accent",
      lapply(seq_along(corps),function(j)tags$td(class=if(num[j])"num",corps[[j]][i]))))))
}
# Équivalent de renderTable() pour tableau().
renderTableau <- function(expr,env=parent.frame()){
  f <- eval(call("function",NULL,substitute(expr)),env)
  renderUI({z <- f(); if(is.data.frame(z)) tableau(z) else z})
}

theme_app <- function(taille=13) theme_minimal(base_size=taille)+
  theme(legend.position="top",strip.text=element_text(face="bold",size=rel(1.05)),
        axis.text=element_text(colour="#34495e"),panel.grid.minor=element_blank())
virgule <- function(x) sub("^-","−",format(x,decimal.mark=",",trim=TRUE))

grapheProfils <- function(a,x,l,theo=FALSE){
  f <- setdiff(names(a$g),c(x,l))
  z <- do.call(rbind,lapply(seq_len(ncol(a$Y)),function(j)
    data.frame(x=a$cells[[x]],serie=a$cells[[l]],
      plan=if(length(f)) factor(modalite(f,a$cells[[f]],a$noms),levels=modalite(f,levels(a$cells[[f]]),a$noms)) else "Toutes les cellules",
      y=a$M[,j],ci=qt(.975,a$df)*sqrt(a$E[j,j]/a$df/a$n),vd=colnames(a$Y)[j],
      theorie=if(is.null(a$muCell)) NA_real_ else a$muCell[,j])))
  z$vd <- factor(z$vd,levels=colnames(a$Y))
  g <- ggplot(z,aes(x,y,group=serie,colour=serie))+geom_line(linewidth=1.1)+
    geom_errorbar(aes(ymin=y-ci,ymax=y+ci),width=.07,linewidth=.7)+geom_point(size=3)+
    facet_grid(vd~plan,scales="free_y")+scale_colour_manual(values=couleurs)+scale_y_continuous(labels=virgule)+
    labs(x=nomme(x,a$noms),y="Moyenne et IC à 95 %",colour=nomme(l,a$noms))+theme_app()
  if(isTRUE(theo)&&!is.null(a$muCell)) g <- g+geom_line(aes(y=theorie),linetype=2,linewidth=1)
  g
}
distances <- function(a) mahalanobis(a$R,rep(0,ncol(a$Y)),a$E/a$df)/(1-1/a$n[a$id])
grapheQQ <- function(a){
  d <- sort(distances(a))
  ggplot(data.frame(q=qchisq(ppoints(length(d)),ncol(a$Y)),d=d),aes(q,d))+
    geom_abline(slope=1,intercept=0,linetype=2,colour=couleurs[4],linewidth=.9)+
    geom_point(colour=couleurs[1],size=2)+scale_x_continuous(labels=virgule)+scale_y_continuous(labels=virgule)+
    labs(x="Quantiles théoriques du χ²",y="Distances observées au carré")+theme_app()
}
grapheCanon <- function(a,k){
  z <- a$axes[[k]]$scores
  gr <- interaction(a$g[facteurs(k)],sep=" · ",drop=TRUE,lex.order=TRUE)
  d <- data.frame(x=z[,1],y=if(ncol(z)>1)z[,2] else 0,g=gr)
  m <- aggregate(cbind(x,y)~g,d,mean)
  if(ncol(z)==1)
    return(ggplot(d,aes(x,g))+geom_point(position=position_jitter(width=0,height=.14,seed=1),alpha=.3,colour=couleurs[1])+
      geom_point(data=m,shape=18,size=6,colour=couleurs[4])+scale_x_continuous(labels=virgule)+labs(x="Dimension 1",y=lib(k,a$noms))+theme_app())
  ggplot(d,aes(x,y))+geom_point(alpha=.15,colour=couleurs[1])+geom_point(data=m,shape=18,size=5,colour=couleurs[4])+
    geom_text(data=m,aes(label=g),vjust=-.9,check_overlap=TRUE,size=4.2)+scale_x_continuous(labels=virgule)+scale_y_continuous(labels=virgule)+
    labs(x="Dimension 1",y="Dimension 2")+theme_app()
}

# Conclusion commune à l'écran, au compte rendu et au rapport HTML.
lectureBox <- function(a){
  b <- a$box
  liste <- function(x) paste0(paste(head(x,3),collapse=" ; "),if(length(x)>3)" ; …")
  if(b$statut=="effectif") return(sprintf("Le test M de Box n’est pas calculable : effectif insuffisant. Chaque cellule doit contenir plus d’observations que de VD (ici, plus de %d). À revoir : %s.",ncol(a$Y),liste(b$cellules)))
  if(b$statut=="singulier") return(sprintf("Le test M de Box n’est pas calculable : la matrice de covariance est singulière dans %s. À revoir : %s. Le nombre d’observations n’est pas en cause.",if(length(b$cellules)>1)"certaines cellules" else "une cellule",liste(b$cellules)))
  debut <- sprintf("M de Box = %s, F(%s, %s) = %s, %s.",fr(b$M,2),fr(b$df1,0),fr(b$df2,0),fr(b$F,2),ptexte(b$p.value))
  paste(debut,if(b$statut=="fragile") sprintf("Le calcul est possible, mais l’approximation n’est pas assez fiable pour conclure. Avec des cellules aussi petites (minimum %d) pour %d VD, le test peut rejeter trop souvent même quand toutes les covariances sont égales.",min(a$n),ncol(a$Y))
    else if(b$p.value<.001) "Les covariances semblent hétérogènes au seuil de 0,001, habituel pour ce test très sensible."
    else "Le test ne signale pas d’hétérogénéité au seuil de 0,001, habituel pour ce test très sensible.")
}

# Note sous le tableau des quatre critères. La borne ne permet de conclure que
# si elle dépasse déjà le seuil.
noteRoy <- function(p,dimensions){
  paste(sprintf("Cet effet a %d dimensions. Le F de Roy est alors une borne supérieure, et la valeur p calculée une borne inférieure de la vraie valeur p.",dimensions),
    if(p<.0001) "Ici, cette borne est inférieure à 0,0001. Cette information ne permet pas de déterminer si la vraie valeur p est inférieure au seuil de signification retenu."
    else if(p<.05) sprintf("La vraie valeur p est donc au moins égale à %s. Cette information ne permet pas de déterminer si elle est inférieure au seuil de 5 %%.",fr(floor(p*1e4)/1e4,4))
    else "Comme cette borne dépasse déjà 0,05, la vraie valeur p la dépasse aussi : Roy ne détecte pas cet effet au seuil de 5 %.")
}
# En type II, un effet est testé en laissant de côté les interactions qui le
# contiennent. Rend NULL quand la question ne se pose pas.
interactionsContenant <- function(a,k) names(a$axes)[vapply(names(a$axes),function(e)e!=k&&all(facteurs(k)%in%facteurs(e)),logical(1))]
# « style="texte" » donne la version à inclure dans un compte rendu.
avisTypeII <- function(a,k,style="avis"){
  sup <- interactionsContenant(a,k)
  if(a$equilibre||a$type!="II"||!length(sup)) return(NULL)
  t <- a$tab[a$tab$Test=="Pillai",]
  act <- intersect(sup,t$Effet[t$p<.05])
  p3 <- pillai(hypothese(projections(a$cells,a$niveaux,a$n,"III")[[k]],a$M,a$n),a$E,a$axes[[k]]$q,a$df)[["p"]]
  p2 <- t$p[t$Effet==k]
  nom <- lib(k,a$noms)
  if(style=="texte") return(paste0("Ce test de type II laisse de côté ",paste(lib(sup,a$noms),collapse=", "),
    if(length(act)) paste0(", alors que ",paste(lib(act,a$noms),collapse=", "),if(length(act)>1)" sont détectées" else " est détectée",". L’effet change donc selon le contexte") else ", non détectée ici",
    ". Avec des moyennes à poids égaux (type III), l’effet ",if(p3<.05)"est aussi détecté" else "n’est pas détecté"," (",ptexte(p3),").",
    if(length(act)) " Il doit donc être décrit à partir des effets simples." else ""))
  paste0("Le type II teste ",nom," en laissant de côté ",paste(lib(sup,a$noms),collapse=", "),". Il compare des moyennes ajustées qui dépendent des effectifs, et non des moyennes à poids égaux.",
    if(length(act)) paste0(" Or ",paste(lib(act,a$noms),collapse=", "),if(length(act)>1)" sont détectées" else " est détectée",". L’effet de ",nom," change donc d’un contexte à l’autre, et ce résumé peut être trompeur.") else "",
    if((p2<.05)!=(p3<.05)) " Le choix du type change ici la conclusion." else "",
    " En type II, ",ptexte(p2),". Avec des moyennes à poids égaux (type III), ",ptexte(p3),".",
    if(length(act)) " Décrivez plutôt les effets simples." else "")
}
unite <- function(a) if(is.null(a$unite)) "" else paste0(" ",a$unite)
