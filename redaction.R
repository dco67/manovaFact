redactionUI <- function()nav_panel("✍ Rédaction",value="red",fil("red"),
 bloc("1 · Rédigez votre compte rendu",
  p("Choisissez un effet en haut de la page, puis écrivez un court paragraphe comme pour un article. Consultez les onglets autant que nécessaire."),
  div(class="status",textOutput("consigne16")),
  textAreaInput("brouillon","Votre texte",rows=9,width="100%",placeholder="Une MANOVA factorielle a été réalisée…"),
  textOutput("mots16"),
  p(class="help-block","Votre texte n’est pas enregistré. Exportez-le avant de fermer la page."),
  actionButton("montrer16","Comparer au modèle",class="btn-primary")),
 conditionalPanel("output.modele16=='oui'",
 bloc("2 · Comparez",
  radioButtons("style16","Présentation du modèle",c("Texte commenté"="note","Compte rendu continu"="texte"),inline=TRUE),
  uiOutput("avisRed"),uiOutput("article16"),h5("Tableau à joindre au texte"),tbl("table16"),
  p(class="help-block",textOutput("legende16",inline=TRUE)),
  downloadButton("txt16","Exporter les textes et le tableau")),
 bloc("3 · Relisez votre texte comme un évaluateur",
 checkboxGroupInput("grille16","Cochez ce que contient votre texte",width="100%",choices=c("Le plan, les facteurs, les VD et l’effectif"="1","Le test utilisé et le seuil"="2","La statistique, les degrés de liberté et la valeur p de l’effet choisi"="3","Une taille d’effet"="4","Le sens des différences, avec des moyennes et leurs unités"="5","Une mise en garde si une interaction est détectée"="6","Ce que les résultats ne permettent pas de conclure"="7")),
 textOutput("bilan16"),uiOutput("contre16"),
 tags$details(tags$summary("Avant de remettre le texte"),
 tags$ul(tags$li("Nommez les facteurs, leurs modalités, les mesures et leurs unités. Précisez le protocole et justifiez l’indépendance."),
 tags$li("Indiquez quelles hypothèses ont été fixées avant l’examen des données et quelles analyses sont exploratoires."),
 tags$li("Si les effectifs sont inégaux, dites pourquoi et nommez le type de sommes de carrés."),
 tags$li("Documentez la normalité, les observations atypiques et les diagnostics de covariance. Décrivez les limites."),
 tags$li("Interprétez les écarts dans leurs unités et par rapport à une différence utile. Vérifiez les estimations et les intervalles."))))))
apa16 <- function(x) if(x<.001)"p < 0,001" else if(x<.05 && round(x,3)==.05)"p < 0,050" else if(x>.999)"p > 0,999" else paste("p =",fr(x,3))
enumere <- function(x) if(length(x)<2) x else paste(paste(head(x,-1),collapse=", "),"et",tail(x,1))
# Moyennes marginales (ou de cellules) de l'effet k, avec erreur type.
tableau16 <- function(a,k){
 m <- moyennesEffet(a,k)
 et <- sqrt(outer(m$h,diag(a$E)/a$df))
 z <- matrix(paste0(fr(m$M,2)," (",fr(et,2),")"),nrow(m$M),dimnames=list(NULL,colnames(a$Y)))
 x <- data.frame(m$g,n=m$n,z,check.names=FALSE)
 names(x)[seq_along(m$g)] <- nomme(names(m$g),a$noms)
 x
}
article16 <- function(a,k){
 t <- a$tab[a$tab$Test=="Pillai",]
 z <- t[t$Effet==k,]
 fac <- facteurs(k)
 n <- nomme(fac,a$noms)
 label <- function(v)lib(v,a$noms)
 titre <- label(k)
 p <- ncol(a$Y); vd <- colnames(a$Y)
 exclus <- if(length(a$exclus)&&a$exclus>0) paste0(" ",if(a$exclus>1)paste(a$exclus,"lignes incomplètes ont été exclues.") else "Une ligne incomplète a été exclue.") else ""
 methode <- paste0(sprintf("Une MANOVA factorielle à effets fixes a été appliquée à %d observations %s selon un plan %s %s (%s). Les facteurs étaient %s. Les %d variables dépendantes étaient %s.",
   nrow(a$Y),if(is.null(a$origine))"importées" else a$origine,if(a$equilibre)"équilibré" else "à effectifs inégaux",paste(a$niveaux,collapse=" × "),effectifs(a),enumere(unname(a$noms)),p,enumere(vd)),
   if(!a$equilibre)sprintf(" Les effets ont été testés avec des sommes de carrés de type %s.",a$type),
   " La trace de Pillai a été retenue pour chaque effet, au seuil nominal de 5 %.",exclus)
 if(length(a$retires)&&a$retires>0) methode <- paste0(methode," ",a$retires," participants ayant abandonné n’ont pas été inclus.")
 lignes <- vapply(seq_len(nrow(t)),function(i){
   h <- t[i,]
   sprintf("%s %s a donné V = %s, F(%s, %s) = %s, %s, η² partiel multivarié = %s.",if(grepl(":",h$Effet))"L’interaction" else "L’effet principal de",label(h$Effet),fr(h$Valeur,3),fr(h$ddl1,0),fr(h$ddl2,0),fr(h$F_approx,2),apa16(h$p),fr(h$eta2_multi,3))
 },character(1))
 sup <- vapply(strsplit(t$Effet,":",fixed=TRUE),function(h)all(fac%in%h)&&length(h)>length(fac),logical(1))
 sig <- t$Effet[sup&t$p<.05]
 m <- moyennesEffet(a,k); ajuste <- m$ajustees
 lecture <- if(z$p>=.05)sprintf("Pour %s, les données ne permettent pas de rejeter l’hypothèse nulle multivariée.",titre) else switch(length(fac),
  sprintf("Les profils moyens différaient entre les modalités de %s, %s.",titre,if(ajuste)"après ajustement pour les effets qui ne contiennent pas ce facteur" else "en moyenne sur les autres facteurs"),
  sprintf("Les différences entre les profils moyens associés à %s variaient selon les modalités de %s%s.",n[1],n[2],if(ncol(a$g)==3)(if(ajuste)", après ajustement pour les effets qui ne contiennent pas cette interaction" else ", en moyenne sur le troisième facteur") else ""),
  sprintf("L’interaction entre %s et %s variait selon les modalités de %s.",n[1],n[2],n[3]))
 if(!is.null(avisTypeII(a,k))) lecture <- paste(lecture,avisTypeII(a,k,"texte")) else if(length(sig))lecture <- paste0(lecture," Ce résultat est une moyenne. Il doit être nuancé par ",if(length(sig)>1)"les interactions détectées" else "l’interaction détectée"," (",paste(label(sig),collapse=", "),").")
 u <- a$axes[[k]]$uni
 suivi <- paste0("Pour ",titre,", les analyses univariées exploratoires ont donné, après correction de Holm : ",
   paste(vapply(seq_len(p),function(i)sprintf("%s, F(%d, %d) = %s, %s, η² partiel = %s",u$VD[i],a$axes[[k]]$q,a$df,fr(u$F_obs[i],2),apa16(u$Holm[i]),fr(u$eta2_partiel[i],3)),character(1)),collapse=" ; "),".")
 # Description de toutes les VD, avec les moyennes que compare le test retenu.
 nature <- if(a$equilibre) "" else if(ajuste) " ajustées (modèle de type II)" else " à poids égaux"
 un <- unite(a)
 niv <- lapply(a$cells[fac],levels)
 signe <- function(x) paste0(ifelse(x>0,"+",""),fr(x,2))
 if(length(fac)==1){
  descriptif <- paste0("Les moyennes marginales",nature," selon ",titre," étaient les suivantes",if(nzchar(un))paste0(", en",un),". ",
    paste(vapply(seq_len(p),function(j)paste0(vd[j]," : ",enumere(paste0(niv[[1]]," (M = ",fr(m$M[,j],2),")"))),character(1)),collapse=" ; "),".")
 }else{
  dif <- function(j){
   x <- array(m$M[,j],lengths(niv))
   if(length(fac)==2) x[dim(x)[1],]-x[1,] else (x[dim(x)[1],dim(x)[2],]-x[1,dim(x)[2],])-(x[dim(x)[1],1,]-x[1,1,])
  }
  ecart <- function(i)paste(tail(niv[[i]],1),"moins",niv[[i]][1])
  descriptif <- paste0(if(length(fac)==2)sprintf("Voici la différence entre modalités de %s (%s) selon %s. ",n[1],ecart(1),n[2]) else
     sprintf("Voici la différence de différences entre %s (%s) et %s (%s) selon %s. ",n[1],ecart(1),n[2],ecart(2),n[3]),
   paste(vapply(seq_len(p),function(j)paste0(vd[j]," : ",enumere(paste0(signe(dif(j))," pour ",modalite(tail(fac,1),tail(niv,1)[[1]],a$noms)))),character(1)),collapse=" ; "),
   ". Ces écarts",if(nzchar(un))paste0(", en",un,","),if(nzchar(nature))paste0(" entre moyennes",nature)," décrivent l’échantillon.",
   if(any(head(lengths(niv),-1)>2))" Seules les modalités extrêmes sont comparées ici. Le tableau donne toutes les moyennes.")
 }
 c("Méthode"=methode,"Postulats"=lectureBox(a),"Description"=descriptif,"Tests multivariés"=paste(lignes,collapse=" "),"Interprétation"=lecture,"Suivis"=suivi)
}
redactionServer <- function(input,output,session,o,focus){
 texte <- reactive(article16(o(),focus()))
 visible <- reactiveVal(FALSE)
 observeEvent(input$montrer16,visible(TRUE))
 observeEvent(list(input$focus,input$source),visible(FALSE))
 output$modele16 <- renderText(if(visible())"oui" else "non")
 outputOptions(output,"modele16",suspendWhenHidden=FALSE)
 output$consigne16 <- renderText(paste0("Effet à rédiger : ",lib(focus(),o()$noms),". Vos sources : les moyennes dans Données, les diagnostics dans Postulats, les tests dans MANOVA et les écarts dans Décomposition."))
 output$mots16 <- renderText({n <- length(strsplit(trimws(if(is.null(input$brouillon))"" else input$brouillon),"\\s+")[[1]]);if(!nzchar(trimws(if(is.null(input$brouillon))"" else input$brouillon)))n <- 0;pluriel(n,"mot","mots")})
 output$bilan16 <- renderText({n <- length(input$grille16);paste0(n," élément",if(n>1)"s"," sur 7. ",if(n==7)"Votre texte couvre l’essentiel." else "Complétez votre texte plus haut, puis revenez à cette liste.")})
 output$avisRed <- renderUI({x <- avisTypeII(o(),focus());if(!is.null(x))div(class="alerte",strong("Type II et interactions. "),x," Le modèle ci-dessous décrit donc les moyennes ajustées que ce test compare.")})
 legende <- reactive(paste0(if(moyennesEffet(o(),focus())$ajustees)"Moyennes ajustées selon le modèle de type II" else "Moyennes à poids égaux"," et, entre parenthèses, leur erreur type",if(nzchar(unite(o())))paste0(" (en",unite(o()),")"),"."))
 output$legende16 <- renderText(legende())
 output$article16 <- renderUI({
  v <- texte()
  notes <- c("Précisez ce que mesure chaque VD. Le plan suppose des observations indépendantes.","Complétez avec vos observations sur le graphique diagnostique.","Lisez les unités et le sens des différences avant de regarder les tests.","Les quatre critères testent la même hypothèse. Un seul est rapporté ici.","Examinez les interactions de plus haut ordre avant les effets marginaux.","Holm porte sur les VD de l’effet choisi. L’êta carré partiel ne donne pas le sens de la différence.")
  tagList(lapply(seq_along(v),function(i)tagList(if(input$style16=="note")h5(names(v)[i]),p(v[[i]]),if(input$style16=="note")div(class="status",notes[i]))))
 })
 output$table16 <- renderTableau(tableau(tableau16(o(),focus()),donnees=TRUE))
 output$contre16 <- renderUI({
   a <- o();k <- focus();u <- a$axes[[k]]$uni
   detect <- a$tab$p[a$tab$Effet==k&a$tab$Test=="Pillai"]<.05
   tagList(p(strong("Formulation à éviter"),tags$blockquote(if(detect)"Toutes les VD diffèrent significativement." else "Les conditions sont équivalentes.")),
    p(strong("Ce que les résultats autorisent"),tags$blockquote(texte()[["Interprétation"]])),
    p(if(detect)sprintf("Le test conjoint concerne le profil. Après Holm, %d VD sur %d %s le seuil pour cet effet. Cette information vient des suivis univariés.",sum(u$Holm<.05),nrow(u),if(sum(u$Holm<.05)>1)"atteignent" else "atteint") else "Une conclusion d’équivalence exigerait des marges définies et une analyse adaptée."))
 })
 output$txt16 <- downloadHandler(function()"Compte_rendu_MANOVA.txt",function(file){
   z <- tableau16(o(),focus())
   lignes <- c(paste(names(z),collapse="\t"),apply(as.matrix(as.data.frame(lapply(z,as.character))),1,paste,collapse="\t"))
   mien <- trimws(if(is.null(input$brouillon))"" else input$brouillon)
   writeLines(enc2utf8(c(if(nzchar(mien))c("MON TEXTE","",mien,"","MODÈLE",""),paste(texte(),collapse="\n\n"),"",paste("Tableau.",legende()),lignes)),file,useBytes=TRUE)
 })
}
# Rapport complet, autonome : graphiques inclus dans la page.
rapportHTML <- function(a,pars=NULL,focal="A",x="A",l="B"){
 profils <- c(varie="directions variées",commun="même direction",oppose="signes alternés")
 effet <- function(z){z$Effet <- lib(z$Effet,a$noms);z}
 reglages <- if(!is.null(pars)) tags$ul(
   tags$li(sprintf("Données simulées, graine %s, n visé de %s par cellule, déséquilibre de %s",fr(pars$graine,0),pars$n,fr(pars$desequilibre,1))),
   tags$li(paste("Corrélation résiduelle",fr(pars$rho,2),"· profil :",profils[[pars$profil]])),
   tags$li(paste("Amplitudes :",paste(vapply(names(a$axes),function(k)paste(lib(k),"=",fr(pars$intensites[[gsub(":","",k)]],2)),character(1)),collapse=" ; "))),
   tags$li(sprintf("Distribution %s · covariances %s",c(normale="normale",asymetrique="asymétrique",extremes="avec valeurs extrêmes")[[pars$distribution]],c(egales="égales",petites="plus fortes dans les petites cellules",grandes="plus fortes dans les grandes cellules")[[pars$covariances]]))) else
   tags$ul(tags$li(paste(if(identical(a$origine,"fictives"))"Facteurs" else "Données importées · facteurs :",enumere(unname(a$noms)))),if(length(a$exclus)&&a$exclus>0)tags$li(pluriel(a$exclus,"ligne incomplète exclue","lignes incomplètes exclues")))
 # L'en-tête est écrit à part : htmltools retirerait son contenu de la page.
 entete <- paste0('<!DOCTYPE html>\n<html lang="fr">\n<head>\n<meta charset="UTF-8">\n<title>MANOVA factorielle</title>\n<style>',
  "body{font:17px/1.5 'Segoe UI',Arial,sans-serif;margin:3% auto;max-width:1000px;padding:0 20px;color:#213c50}h1,h2{color:#20394f}table{border-collapse:collapse;margin:12px 0}td,th{padding:6px 12px;border-bottom:1px solid #cededd;text-align:left}.num{text-align:right}th{background:#e7f4f2}img{max-width:100%;height:auto}.zone{overflow-x:auto}","</style>\n</head>\n")
 corps <- tags$body(h1("MANOVA factorielle"),
   p(sprintf("Plan %s %s à effets fixes · %d cellules, %s · N = %d · %d VD",if(a$equilibre)"équilibré" else "à effectifs inégaux",paste(a$niveaux,collapse=" × "),nrow(a$cells),effectifs(a),nrow(a$Y),ncol(a$Y))),
   if(!a$equilibre)p(paste("Sommes de carrés de type",a$type)),if(identical(a$origine,"fictives"))p("Étude guidée : données fictives, notes sur 100 points."),if(length(a$retires)&&a$retires>0)p(paste(a$retires,"participants ayant abandonné ont été retirés.")),reglages,
   h2("Moyennes"),div(class="zone",tableau(data.frame(a$cells,a$M,Effectif=a$n,check.names=FALSE),a$noms,donnees=TRUE)),
   htmltools::plotTag(print(grapheProfils(a,x,l,!is.null(pars))+theme(text=element_text(size=17))),alt="Profils des moyennes par cellule",width=950,height=130+210*ncol(a$Y)),
   h2("Postulats"),p(lectureBox(a)),
   htmltools::plotTag(print(grapheQQ(a)+theme(text=element_text(size=17))),alt="Distances de Mahalanobis et quantiles théoriques",width=850,height=400),
   h2("Tests multivariés"),div(class="zone",tableau(effet(a$tab[c("Effet","Test","Valeur","F_approx","ddl1","ddl2","p","borne")]))),
   if(any(a$tab$borne))p("« ≥ » et « borne » signalent une borne inférieure pour Roy : la vraie valeur p lui est au moins égale. Une borne sous le seuil ne permet pas de conclure."),
   if(!a$equilibre)tagList(h2("Comparaison des types de sommes de carrés (Pillai)"),div(class="zone",tableau(comparerTypes(a)))),
   lapply(names(a$axes),function(k)tagList(h2(paste("Suivis univariés ·",lib(k,a$noms))),div(class="zone",tableau(a$axes[[k]]$uni)),
    p(paste("Racines canoniques :",paste(fr(a$axes[[k]]$lambda,4),collapse=" ; "))))),
   h2(paste("Comparaisons simples ·",a$noms[[focal]])),p(paste("Le contexte indique :",paste(nomme(setdiff(names(a$g),focal),a$noms),collapse=" · "))),
   div(class="zone",tableau(simples(a,focal))),
   if(!a$equilibre&&a$type=="II")tagList(h2("Précautions liées au type II"),lapply(names(a$axes),function(k){x <- avisTypeII(a,k);if(!is.null(x))p(x)})),
   p(sprintf("Produit le %s avec MANOVA factorielle 2.2.",format(Sys.Date(),"%d/%m/%Y"))))
 paste0(entete,as.character(corps),"\n</html>\n")
}
