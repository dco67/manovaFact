# Expériences autonomes. Les exemples numériques ne modifient pas le plan de travail.
defi <- function(nom,question,options,bonne,raison)list(nom=nom,q=question,options=options,bonne=bonne,raison=raison)
defis <- list(
 defi("Des marges identiques","Les moyennes d’une VD sont 8 puis 12 pour A1 et A2 à B1, et 12 puis 8 à B2. Les autres VD reproduisent le même profil. Dans le plan équilibré, quels effets de population subsistent ?",
 c("A et B seuls","A × B seul","Aucun effet"),2,"Les deux marges valent 10. L’effet simple de A passe de +4 à −4. La différence de différences vaut −8, même si les effets marginaux sont nuls."),
 defi("Une moyenne trompeuse","Le gain moyen de A2 par rapport à A1 est de 2 points dans un plan équilibré. Le gain à B1 est de 7 points. Quel est le gain à B2 ?",
 c("−3 points","+2 points","+5 points"),1,"La moyenne des deux effets simples est 2. Leur somme vaut donc 4. Il reste 4 − 7 = −3 à B2. Présenter seulement le gain moyen ferait disparaître cette inversion."),
 defi("Deux ANOVA silencieuses","Deux VD sont fortement corrélées (ρ = 0,80). A les déplace en sens opposés. Les deux ANOVA donnent p = 0,447 et p = 0,051. Que peut donner la MANOVA ?",
 c("Elle échoue nécessairement aussi","Elle rejette nécessairement","Elle peut détecter A grâce à un contraste peu variable"),3,"Avec des variances unitaires, la variance résiduelle de Y1 − Y2 vaut 0,40. Les déplacements de sens opposés s’additionnent sur cette différence. Le test conjoint peut donc faire apparaître un signal difficile à distinguer sur chaque VD."),
 defi("L’interaction qui s’annule","Sur chaque VD, la différence de différences A × B vaut +6 à C1 et −6 à C2. Quel profil attendez-vous dans la population équilibrée ?",
 c("A × B nulle en moyenne et interaction triple présente","Les deux interactions sont nulles","Seule A × B est présente"),1,"Les interactions doubles s’annulent en moyenne. Leur différence entre C2 et C1 vaut −12. La moyenne et le contraste entre panneaux répondent à deux questions distinctes."),
 defi("Corrélation et contraste","A déplace deux VD de même variance en sens opposés et avec la même amplitude. Que devient la puissance pour ce profil lorsque ρ passe de 0 à 0,80, à effectif constant ?",
 c("Elle diminue","Elle augmente","Elle reste constante"),2,"Le signal est porté par la différence des scores. Sa variance résiduelle passe de 2 à 0,40 alors que le signal reste le même. La séparation standardisée augmente."),
 defi("Corrélation et somme","A déplace maintenant les deux VD de même variance dans le même sens avec la même amplitude. Que devient la puissance lorsque ρ passe de 0 à 0,80 ?",
 c("Elle augmente","Elle reste constante","Elle diminue"),3,"Le signal est porté par la somme. Sa variance résiduelle passe de 2 à 3,60. Les deux mesures apportent une information de plus en plus redondante pour ce profil."),
 defi("Quatre VD de plus","Une MANOVA sur deux VD donne p = 0,027. On ajoute quatre VD indépendantes sans effet de population en gardant les mêmes personnes. Le résultat peut-il passer au-dessus de 0,05 ?",
 c("Oui, le coût des dimensions ajoutées peut dominer","Non, les deux premières VD restent inchangées","Oui, cela arrive toujours"),1,"Le test porte sur un vecteur plus long. L’ajout de dimensions modifie les degrés de liberté et le bruit pris en compte. Cet exemple ne justifie pas de sélectionner les VD après examen des valeurs p."),
 defi("Portée pratique","Une intervention est jugée utile si elle améliore le score de lecture d’au moins 3 points. Le test conjoint de trois VD donne p < 0,001. Le gain de lecture est de 0,6 point avec un IC à 95 % de 0,2 à 1,0. Quelle conclusion est défendable ?",
 c("Le seuil d’utilité est atteint","Le test conjoint détecte un effet, mais l’intervalle de lecture reste sous le seuil utile","Aucune des VD ne change"),2,"La MANOVA teste un vecteur. Le critère pratique concerne une mesure et une unité précises. Même la borne supérieure de l’intervalle de lecture est ici inférieure à 3."),
 defi("La direction cachée","Les centres de deux groupes sont (10, 10) et (12, 8). Les deux VD ont des variances résiduelles égales et une corrélation de 0,7. Quelle combinaison sépare le mieux les groupes ?",
 c("Y1 + Y2","Y1 seule","Y1 − Y2"),3,"La somme vaut 20 dans les deux groupes. La différence passe de 0 à 4 et la corrélation positive réduit sa dispersion. Ici la direction de séparation est proportionnelle à (1, −1)."),
 defi("Même population, autre tirage","On répète exactement le même plan avec de nouvelles observations. Pillai franchit le seuil de 5 % dans le premier tirage et pas dans le deuxième. Que peut-on en déduire ?",
 c("La population a changé","Les deux décisions sont compatibles avec le même effet de population","Le premier effet est nécessairement plus grand dans la population"),2,"Le test varie avec les moyennes et la covariance estimées. Une différence entre deux décisions ne teste pas une différence entre les effets. Comparez les estimations puis la fréquence de rejet sur des séries entières."),
 defi("Des effectifs inégaux","Les moyennes d’une VD valent 10 à B1 et 20 à B2, pour A1 comme pour A2. Le groupe A1 compte 30 personnes à B1 et 10 à B2. Le groupe A2 en compte 10 à B1 et 30 à B2. Que montre la comparaison des moyennes brutes de A1 et A2 ?",
 c("Un écart de 5 points qui vient des effectifs, pas de A","Un écart de 5 points qui démontre un effet de A","Aucun écart, puisque A n’a pas d’effet"),1,"La moyenne brute vaut 12,5 dans A1 et 17,5 dans A2, parce que A2 contient surtout des personnes de B2. À poids égaux, les deux moyennes valent 15. Un test de type III compare ces dernières."))
# Pourquoi chaque mauvaise réponse ne convient pas (NA pour la bonne).
erreursDefis <- list(
 c("Les marges de A valent toutes deux 10, et celles de B aussi. Aucun effet principal ne subsiste.",NA,"Les marges sont égales, mais les cellules ne le sont pas. L’écart entre A1 et A2 change de signe d’une modalité de B à l’autre."),
 c(NA,"+2 est la moyenne des deux gains. Ce serait aussi le gain à B2 seulement si les deux gains étaient égaux.","5 est l’écart entre le gain à B1 et le gain moyen (7 − 2). Il faut maintenant retirer ce même écart à la moyenne."),
 c("La MANOVA ne résume pas les ANOVA. Elle examine aussi des combinaisons de VD, comme leur différence.","Rien n’est garanti d’avance. Le résultat dépend de l’échantillon et de la direction de l’effet.",NA),
 c(NA,"Chaque panneau montre bien une interaction de 6 points. C’est leur moyenne qui s’annule, pas les interactions elles-mêmes.","En moyenne sur C, +6 et −6 s’annulent. A × B est justement ce qui disparaît."),
 c("Ce serait vrai si les deux VD bougeaient dans le même sens. Ici, elles bougent en sens opposés.",NA,"L’amplitude reste la même, mais le bruit de la différence Y1 − Y2 change avec la corrélation."),
 c("Ce serait vrai pour des déplacements de sens opposés. Ici, les deux VD bougent ensemble et se répètent de plus en plus.","Le signal ne change pas, mais le bruit de la somme Y1 + Y2 dépend de la corrélation.",NA),
 c(NA,"Leurs données ne changent pas, mais le test porte maintenant sur six VD à la fois. Ce n’est plus la même hypothèse.","C’est possible, pas automatique. Des VD corrélées aux premières peuvent même augmenter la puissance."),
 c("p < 0,001 indique qu’un écart existe quelque part dans le profil. Cette valeur ne dit rien de sa taille en lecture.",NA,"L’intervalle de lecture va de 0,2 à 1,0 et exclut zéro. Un gain existe, mais il faut regarder sa taille."),
 c("Calculez la somme dans chaque groupe : 20 et 20. Elle ne les sépare pas du tout.","Y1 distingue les groupes, mais laisse de côté l’information de Y2, qui varie en sens inverse.",NA),
 c("Relisez l’énoncé : le plan est exactement le même. Seul l’échantillon a changé.",NA,"L’effet de population est le même dans les deux cas. Ce sont les estimations qui varient d’un tirage à l’autre."),
 c(NA,"A1 et A2 ont les mêmes moyennes à B1, et aussi à B2. L’écart ne peut donc pas venir de A.","A n’a pas d’effet, mais la moyenne brute mélange A et B. Calculez-la en tenant compte des effectifs."))
defisUI <- function()nav_panel("🤔 Prédictions",value="pred",
 bloc("Prédire, puis confronter",p("Les onze situations utilisent leurs propres données. Les réglages du panneau latéral restent inchangés."),
 selectInput("cas","Situation",setNames(seq_along(defis),paste(seq_along(defis),vapply(defis,'[[',character(1),"nom"),sep=" · ")),width="100%"),
 uiOutput("enonce"),actionButton("validerD","Confronter ma prédiction",class="btn-primary"),
 actionButton("suivantD","Situation suivante"),hr(),uiOutput("retourD"),textOutput("progressD")))
preuve <- function(i){
 if(i%in%c(1,2,4,9,11)){
  m <- switch(as.character(i),"1"=data.frame(B=c("B1","B2"),A1=c(8,12),A2=c(12,8),Gain=c(4,-4)),
   "2"=data.frame(Contexte=c("B1","B2","Marge"),Gain=c(7,-3,2)),
   "4"=data.frame(Contexte=c("C1","C2","Marge","C2 − C1"),Interaction=c(6,-6,0,-12)),
   "9"=data.frame(Groupe=1:2,Somme=c(20,20),Différence=c(0,4)),
   "11"=data.frame(Groupe=c("A1","A2"),"n à B1"=c(30,10),"n à B2"=c(10,30),"Moyenne brute"=c(12.5,17.5),"Moyenne à poids égaux"=c(15,15),check.names=FALSE))
  return(m)
 }
 if(i==8)return(data.frame(Gain=.6,Inférieure=.2,Supérieure=1,Seuil=3))
 if(i%in%c(5,6)){
  rho <- c(0,.4,.8)
  # Effet marginal A de rang un, N=80, 4 cellules, p=2. Non-centralité du F exact.
  variance <- 2*(1+if(i==5)-rho else rho)
  nc <- 80*(2*.15)^2/variance
  return(data.frame(Corrélation=rho,Variance=variance,Puissance=pc(pf(qf(.95,2,75),2,75,ncp=nc,lower.tail=FALSE))))
 }
 if(i==7){
  a <- simuler(c(2,2),20,2,0,5,c(A=.15),"commun")
  y <- cbind(a$Y,matrix(rnorm(320),80))
  return(data.frame(VD=c(2,6),Pillai_p=sapply(c(2,6),function(k)analyser(list(g=a$g,Y=structure(y[,seq_len(k)],dimnames=list(NULL,paste0("Y",seq_len(k))))))$tab$p[1])))
 }
 s <- if(i==3)6 else c(1,2,3,4)
 do.call(rbind,lapply(s,function(seed){
  a <- analyser(simuler(c(2,2),20,2,if(i==3).8 else 0,seed,c(A=if(i==3).12 else .15),"oppose"))
  data.frame(Graine=seed,ANOVA_1=a$axes$A$uni$p[1],ANOVA_2=a$axes$A$uni$p[2],Pillai_p=a$tab$p[1])
 }))
}
defisServer <- function(input,output,session){
 id <- reactive({req(input$cas);as.integer(input$cas)})
 memo <- reactiveVal(list())
 output$enonce <- renderUI({
  i <- id(); d <- defis[[i]]
  radioButtons(paste0("repD",i),d$q,setNames(1:3,d$options),selected=character(0),width="100%")
 })
 observeEvent(input$validerD,{
  i <- id(); x <- input[[paste0("repD",i)]]
  if(!isTRUE(x%in%as.character(1:3))){showNotification("Sélectionnez d’abord une réponse.");return()}
  m <- memo();k <- as.character(i);x <- as.integer(x)
  # « premier » garde la première réponse, « vu » dit si la solution est affichée.
  m[[k]] <- list(rep=x,premier=if(is.null(m[[k]])) x else m[[k]]$premier,vu=x==defis[[i]]$bonne)
  memo(m)
 })
 observeEvent(input$voirD,{m <- memo();k <- as.character(id());req(m[[k]]);m[[k]]$vu <- TRUE;memo(m)})
 observeEvent(input$suivantD,updateSelectInput(session,"cas",selected=as.character(id()%%length(defis)+1)))
 output$progressD <- renderText({
  ok <- sum(vapply(names(memo()),function(k)memo()[[k]]$premier==defis[[as.integer(k)]]$bonne,logical(1)))
  paste0(pluriel(length(memo()),"situation explorée","situations explorées")," sur ",length(defis),if(length(memo()))paste0(", dont ",pluriel(ok,"réussie","réussies")," au premier essai"),".")
 })
 output$retourD <- renderUI({
  i <- id();d <- defis[[i]];r <- memo()[[as.character(i)]]
  req(r)
  faux <- r$rep!=d$bonne
  if(faux&&!r$vu) return(div(class="alerte",p(strong("Pas tout à fait. "),"Vous avez choisi : ",tags$q(d$options[r$rep],.noWS="outside")),p(erreursDefis[[i]][r$rep]),
    p("Changez votre réponse et confrontez-la de nouveau, ou affichez la solution."),actionButton("voirD","Voir la solution",class="btn-outline-primary")))
  z <- preuve(i)
  names(z) <- sub("^(ANOVA_[12])$","p · \\1",sub("Pillai_p","p · Pillai",names(z)))
  names(z) <- sub("ANOVA_","ANOVA de Y",names(z))
  for(k in grep("^p · ",names(z)))z[[k]] <- pfr(z[[k]])
  tagList(div(class="status",strong(if(faux)"Solution" else "Prédiction confirmée"),
   if(faux)p("Votre réponse : ",tags$q(d$options[r$rep],.noWS="outside"),". ",erreursDefis[[i]][r$rep]),p(strong(d$options[d$bonne])),p(d$raison)),
   div(class="scroll",tableau(z)),
   if(i%in%c(5,6))helpText("Puissance théorique du F non central associé à A dans un plan 2 × 2, 20 observations par cellule, amplitude 0,15 par VD et variances unitaires. Le seuil vaut 5 %."),
   if(i%in%c(3,7,10))helpText("Tirages illustratifs choisis à l’avance, 20 observations par cellule dans un plan 2 × 2. Les valeurs p des ANOVA sont brutes."))
 })
}
