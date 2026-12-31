# ---------------------------------------------------------------------------
# Étude guidée : données fictives, en points sur 100, qui servent de fil
# conducteur dans tous les onglets.
# ---------------------------------------------------------------------------
utile <- 5   # écart jugé utile, fixé avant l'analyse
lireEtude <- function(abandons=FALSE){
  d <- lireCSV("Etude_guidee.csv")
  retires <- if(abandons) sum(d$Abandon=="Oui") else 0
  if(abandons) d <- d[d$Abandon=="Non",]
  g <- data.frame(factor(d[["Méthode"]],c("Exposé","Exercices")),factor(d[["Rétroaction"]],c("Différée","Immédiate")))
  names(g) <- c("Méthode","Rétroaction")
  Y <- as.matrix(d[c("Compréhension","Rédaction")]); rownames(Y) <- NULL
  list(g=g,Y=Y,noms=names(g),unite="points",origine="fictives",retires=retires)
}
etudeUI <- function() div(class="fil-carte",
  p(strong("Une étude fictive, pour apprendre.",.noWS="outside")),
  p("160 étudiants suivent seuls un cours en ligne. Le hasard attribue à chacun :"),
  tags$ul(tags$li(strong("une méthode : ",.noWS="outside"),"exposé ou exercices ;"),tags$li(strong("une rétroaction : ",.noWS="outside"),"différée ou immédiate.")),
  p("Deux notes sur 100 sont mesurées à la fin : ",strong("compréhension",.noWS="outside")," et ",strong("rédaction",.noWS="outside"),"."),
  p(sprintf("Avant de commencer, l’équipe a jugé qu’un écart de %d points serait utile en pratique.",utile)),
  checkboxInput("abandons","Retirer les étudiants qui ont abandonné",FALSE),
  helpText("Les cellules deviennent alors inégales. Comparez les résultats avant et après."))

# Effets simples de la rétroaction pour chaque méthode, toutes VD.
effetsSimplesEtude <- function(a) lapply(levels(a$cells$A),function(m)
  decomposer(a,c("B","A"),list(c(1,2),NULL),"1/2",list(NULL,m)))
signeFr <- function(x,d=1) paste0(ifelse(x>0,"+",""),fr(x,d))
lireEcart <- function(inf,sup) {
  if(inf>=utile||sup<= -utile) "L’écart utile est donc bien établi." else
  if(inf>-utile&&sup<utile) sprintf("L’écart reste donc inférieur à %d points dans un sens comme dans l’autre.",utile) else
  sprintf("Les données restent compatibles avec un écart d’au moins %d points comme avec un écart plus faible%s.",utile,if(inf<0&&sup>0)", et même avec l’absence d’écart" else "")
}
filContenu <- list(
 red=list("Rédigez le résultat de l’interaction Méthode × Rétroaction pour des lecteurs qui enseignent. Que doivent-ils retenir, et avec quelle prudence ?",function(a){
   e <- effetsSimplesEtude(a); u <- function(i,j)paste0(signeFr(e[[i]]$detail$Estimation[j])," points")
   paste0("Une phrase centrale possible : « L’effet de la rétroaction immédiate dépendait de la méthode. Avec les exercices, elle s’accompagnait de meilleures notes en compréhension (",u(2,1),") et en rédaction (",u(2,2),"). Avec l’exposé, la rédaction était plus faible (",u(1,2),"). » Ajoutez les intervalles, rappelez l’écart utile de ",utile," points et évitez de généraliser à d’autres cours.")}),
 data=list("Quelle combinaison obtient la meilleure moyenne en compréhension ? Est-ce la même en rédaction ?",function(a){
   i <- apply(a$M,2,which.max); n <- function(j)paste(a$cells$A[j],"+",tolower(a$cells$B[j]))
   paste0("En compréhension, ",n(i[1])," arrive en tête (",fr(a$M[i[1],1],1)," points). En rédaction, ",if(i[1]==i[2])"c’est la même combinaison" else n(i[2])," (",fr(a$M[i[2],2],1)," points). Regardez aussi la moins bonne : en rédaction, il s’agit de ",n(which.min(a$M[,2]))," (",fr(min(a$M[,2]),1)," points). Le même type de rétroaction peut donc accompagner le meilleur et le pire résultat.")}),
 prof=list("Pour chacune des deux notes, la rétroaction immédiate aide-t-elle autant avec un exposé qu’avec des exercices ?",function(a){
   e <- lapply(effetsSimplesEtude(a),function(d)d$detail$Estimation)
   sprintf("Avec l’exposé, passer à la rétroaction immédiate change la compréhension de %s points et la rédaction de %s. Avec les exercices, les changements sont de %s et %s. En rédaction, le sens s’inverse : les droites se croisent. Un test devra dire si cette différence dépasse ce que le hasard peut produire.",signeFr(e[[1]][1]),signeFr(e[[1]][2]),signeFr(e[[2]][1]),signeFr(e[[2]][2]))}),
 post=list("Qu’est-ce qui rend l’indépendance crédible dans cette étude ? Dans quel cas ne le serait-elle plus ?",function(a)
   paste("Chaque étudiant suit le cours seul et reçoit sa condition au hasard. Si des groupes entiers avaient travaillé ensemble, les notes d’un même groupe se ressembleraient et le modèle ne conviendrait plus. Pour les covariances :",lectureBox(a))),
 geo=list("Choisissez l’effet Méthode × Rétroaction. Dans quel sens les flèches déplacent-elles les quatre centres ?",function(a)
   "Les flèches vont dans deux sens opposés. L’interaction rapproche deux cellules des notes élevées et en éloigne deux autres, de la même quantité. C’est pourquoi elle disparaît quand on fait la moyenne."),
 test=list("Quel effet lisez-vous en premier ? Que pouvez-vous conclure, et que ne pouvez-vous pas conclure ?",function(a){
   t <- a$tab[a$tab$Test=="Pillai",]; z <- t[t$Effet=="A:B",]
   paste0("On commence par l’interaction : V = ",fr(z$Valeur,3),", ",ptexte(z$p),". ",if(z$p<.05)"L’effet de la rétroaction sur le profil des deux notes dépend donc de la méthode. Le test ne dit ni pour quelle méthode, ni dans quel sens, ni si l’écart est utile. Les effets principaux deviennent des moyennes de situations différentes." else "Les données ne permettent pas de conclure que l’effet de la rétroaction dépend de la méthode.",
     " Pour la méthode elle-même, ",ptexte(t$p[t$Effet=="A"]),if(!a$equilibre)". Comparez avec les données complètes : retirer des étudiants peut suffire à faire changer une décision." else ".")}),
 decomp=list(sprintf("Avec les exercices, la rétroaction immédiate apporte-t-elle au moins %d points ? Fixez la méthode et lisez l’intervalle.",utile),function(a){
   e <- effetsSimplesEtude(a)[[2]]$detail
   paste0("Avec les exercices, l’écart estimé en compréhension est de ",signeFr(e$Estimation[1])," points (IC à 95 % de ",fr(e$Borne_inf[1],1)," à ",fr(e$Borne_sup[1],1),"). ",lireEcart(e$Borne_inf[1],e$Borne_sup[1])," En rédaction, il est de ",signeFr(e$Estimation[2])," points (de ",fr(e$Borne_inf[2],1)," à ",fr(e$Borne_sup[2],1),"). ",lireEcart(e$Borne_inf[2],e$Borne_sup[2]))}),
 axes=list("Pour l’interaction, laquelle des deux notes est la plus liée à la dimension ? Quel nom donneriez-vous à cette dimension ?",function(a){
   s <- abs(a$axes[["A:B"]]$structure[,1]); i <- which.max(s)
   paste0("La plus forte corrélation avec la dimension est celle de la ",tolower(names(s)[i])," (",fr(s[i],2)," en valeur absolue, contre ",fr(min(s),2),"). La dimension reflète donc surtout cette note. Un nom comme « qualité de la production écrite » serait défendable, à condition de rappeler que l’autre note y participe aussi.")}))
fil <- function(id) conditionalPanel("input.source=='etude'",div(class="fil",
  p(strong("🧵 Étude guidée. ",.noWS="outside"),filContenu[[id]][[1]]),
  tags$details(tags$summary("Voir une lecture possible"),p(textOutput(paste0("fil_",id),inline=TRUE)))))
etudeServer <- function(input,output,session,o) lapply(names(filContenu),function(id){
  output[[paste0("fil_",id)]] <- renderText({req(input$source=="etude",identical(o()$origine,"fictives"));filContenu[[id]][[2]](o())})
  outputOptions(output,paste0("fil_",id),suspendWhenHidden=FALSE)
})
