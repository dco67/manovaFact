server <- function(input,output,session){
  # ---- Données --------------------------------------------------------------
  observeEvent(input$draw,updateNumericInput(session,"seed",value=input$seed%%10000000+1))
  param <- reactive({
    k <- c(input$A,input$B,if(input$nf=="3") input$C)
    ok <- function(x,a,b) all(is.finite(x)&x>=a&x<=b&x==floor(x))
    validate(need(ok(k,2,4),"Chaque facteur doit avoir 2, 3 ou 4 modalités."),
             need(ok(input$n,8,200),"L’effectif par cellule doit être un entier de 8 à 200."),
             need(ok(input$p,2,6),"Le nombre de VD doit être un entier de 2 à 6."),
             need(ok(input$seed,1,1e7),"La graine doit être un entier de 1 à 10 000 000."))
    a <- setNames(vapply(seq_along(eff),function(i) input[[paste0("m",i)]],numeric(1)),eff)
    d <- if(is.null(input$desequilibre)) 0 else input$desequilibre
    list(k=k,n=input$n,p=input$p,rho=input$rho,graine=input$seed,intensites=a,profil=input$profil,desequilibre=d,
      distribution=if(is.null(input$distribution)) "normale" else input$distribution,covariances=if(is.null(input$covariances)) "egales" else input$covariances)
  })
  type <- reactive(if(identical(input$typeSC,"II")) "II" else "III")
  chemin <- reactiveVal(NULL)
  observeEvent(input$file,chemin(list(f=input$file$datapath,exemple=FALSE)))
  observeEvent(input$exemple,chemin(list(f="Exemple.csv",exemple=TRUE,clic=input$exemple)))
  brut <- reactive({
    req(chemin())
    tryCatch(lireCSV(chemin()$f,input$sep,input$decimal),error=function(e) conditionMessage(e))
  })
  fichier <- reactive({
    validate(need(is.data.frame(brut()),if(is.character(brut())) brut() else ""))
    brut()
  })
  output$lu <- renderText(attr(fichier(),"lecture"))
  observeEvent(brut(),{
    if(!is.data.frame(brut())) return()
    x <- candidats(brut()); ex <- isTRUE(chemin()$exemple)
    garder <- function(vieux,offre) if(length(vieux)&&all(vieux%in%offre)) vieux else character()
    fac <- if(ex) c("Methode","Retour","Contexte") else garder(input$fac,x$fac)
    vd <- if(ex) c("Rappel","Precision","Transfert") else garder(input$vd,x$vd)
    updateSelectizeInput(session,"fac",choices=x$fac,selected=fac)
    updateSelectizeInput(session,"vd",choices=x$vd,selected=vd)
  })
  obj <- reactive({
    if(input$source=="etude") return(lireEtude(isTRUE(input$abandons)))
    if(input$source=="sim") return(c(do.call(simuler,param()),origine="simulées"))
    validate(need(!is.null(chemin()),"Chargez l’exemple ou importez un fichier CSV dans le panneau de gauche."))
    d <- fichier()
    x <- candidats(d)
    validate(need(length(x$fac)>=2,"Aucun plan factoriel reconnu : il faut au moins deux colonnes ayant de 2 à 4 valeurs distinctes."),
             need(length(x$vd)>=2,"Moins de deux colonnes numériques reconnues. Vérifiez les décimales dans « Format du fichier »."))
    f <- input$fac; v <- input$vd
    validate(need(length(f)%in%2:3&&length(v)%in%2:6&&!length(intersect(f,v)),"Choisissez deux ou trois facteurs, puis de deux à six VD, dans le panneau de gauche."))
    req(all(c(f,v)%in%names(d)))
    z <- preparer(d,f,v)
    validate(need(nrow(z$Y)>0,"Toutes les lignes contiennent au moins une valeur manquante."))
    z
  })
  o <- reactive({
    a <- obj()
    tryCatch(analyser(a,type()),error=function(e)validate(need(FALSE,conditionMessage(e))))
  })
  # Ne change que si les facteurs, leurs modalités ou les VD changent.
  forme <- reactiveVal(NULL)
  observe(forme(list(niveaux=lapply(o()$cells,levels),vd=colnames(o()$Y),noms=o()$noms)),priority=10)
  observeEvent(forme(),{
    s <- forme()
    ef <- effets(length(s$niveaux))
    fac <- setNames(names(s$niveaux),s$noms)
    majListe(session,input,"focus",setNames(ef,lib(ef,s$noms)),tail(ef,1))
    majListe(session,input,"horizontal",fac,"A")
    majListe(session,input,"focal",fac,"A")
  })
  observe({
    s <- forme(); req(s,input$horizontal)
    fac <- setNames(names(s$niveaux),s$noms)
    majListe(session,input,"ligne",fac[fac!=input$horizontal])
  })

  # ---- Barre d'état ---------------------------------------------------------
  output$inegal <- renderText(if(o()$equilibre)"non" else "oui")
  outputOptions(output,"inegal",suspendWhenHidden=FALSE)
  output$etat <- renderText({
    a <- o()
    paste0(if(identical(a$origine,"fictives"))"Étude guidée · ","Plan ",paste(a$niveaux,collapse=" × ")," · ",nrow(a$cells)," cellules · ",effectifs(a)," · N = ",nrow(a$Y)," · ",ncol(a$Y)," VD")
  })
  output$avis <- renderUI({
    x <- o()$exclus; r <- o()$retires
    if(length(r)&&r>0) return(div(class="alerte",r,"étudiants ayant abandonné ont été retirés. Cherchez toujours à savoir pourquoi : si les plus en difficulté quittent une condition, les moyennes de cette condition montent artificiellement."))
    if(length(x)&&x>0) div(class="alerte",pluriel(x,"ligne incomplète a été retirée","lignes incomplètes ont été retirées"),
      "avant l’analyse. Demandez-vous pourquoi ces valeurs manquent : si l’absence dépend de ce qui est mesuré, les résultats peuvent être biaisés.")
  })
  focus <- reactive({req(input$focus%in%names(o()$axes));input$focus})
  axe <- reactive(o()$axes[[focus()]])

  # ---- Navigation -----------------------------------------------------------
  aller <- function(onglet,groupe="",sous=""){nav_select("tabs",onglet);if(nzchar(groupe))nav_select(groupe,sous)}
  lapply(parcours,function(x)observeEvent(input[[x[1]]],{
    if(x[5]=="prof"&&input$source=="sim") updateCheckboxInput(session,"theo",value=TRUE)
    aller(x[3],x[4],x[5])
  }))

  # ---- Explorer -------------------------------------------------------------
  donnees <- reactive({
    a <- o(); g <- a$g
    names(g) <- a$noms
    data.frame(g,a$Y,check.names=FALSE)
  })
  output$moy <- renderTableau({a <- o();tableau(data.frame(a$cells,a$M,Effectif=a$n,check.names=FALSE),a$noms,donnees=TRUE)})
  output$marg <- renderTableau({
    a <- o(); m <- marges(a,facteurs(focus()))
    z <- m$M; colnames(z) <- colnames(a$Y)
    aj <- moyennesEffet(a,focus())
    if(aj$ajustees){
      b <- m$brut; colnames(b) <- paste(colnames(a$Y),"(brute)")
      x <- aj$M; colnames(x) <- paste(colnames(a$Y),"(type II)")
      z <- cbind(z,x,b)[,c(matrix(seq_len(3*ncol(a$Y)),nrow=3,byrow=TRUE))]
    } else if(!a$equilibre){
      b <- m$brut; colnames(b) <- paste(colnames(a$Y),"(brute)")
      z <- cbind(z,b)[,c(rbind(seq_len(ncol(a$Y)),seq_len(ncol(a$Y))+ncol(a$Y)))]
    }
    tableau(data.frame(m$g,z,Effectif=m$n,check.names=FALSE),a$noms,donnees=TRUE)
  })
  output$margTexte <- renderText(paste0(if(o()$equilibre)"Les cellules ayant le même effectif, chaque moyenne marginale est aussi la moyenne de toutes les observations concernées." else
    "La première valeur donne le même poids à chaque cellule. La moyenne « brute » donne le même poids à chaque observation : elle dépend donc aussi des effectifs.",
    if(moyennesEffet(o(),focus())$ajustees)" La moyenne « type II » est celle que compare le test choisi : elle est ajustée pour les autres effets, sans tenir compte des interactions qui contiennent celui-ci."))
  output$raw <- renderTableau(tableau(head(donnees(),100),donnees=TRUE))
  output$export <- downloadHandler(function()"Plan_MANOVA.csv",function(file)write.csv2(donnees(),file,row.names=FALSE,fileEncoding="UTF-8"))
  output$profils <- renderPlot({
    a <- o(); x <- input$horizontal; l <- input$ligne
    req(length(unique(c(x,l)))==2,all(c(x,l)%in%names(a$g)))
    grapheProfils(a,x,l,input$theo)
  },height=function() 130+210*ncol(o()$Y),res=96,alt="Moyennes par cellule reliées selon les modalités du facteur en abscisse, avec IC à 95 %.")
  output$box <- renderText(lectureBox(o()))
  output$boxInegal <- renderUI(if(!o()$equilibre) div(class="alerte",style="margin-top:12px",
    "Les effectifs sont inégaux. Dans ce cas, des covariances différentes faussent davantage les tests : ils deviennent trop permissifs si les plus petites cellules sont aussi les plus dispersées, et trop sévères dans le cas contraire."))
  output$qq <- renderPlot(grapheQQ(o()),res=96,alt="Distances de Mahalanobis des résidus comparées aux quantiles du khi carré.")
  output$corr <- renderTableau(tableau(data.frame(VD=colnames(o()$Y),cor(o()$R),check.names=FALSE),donnees=TRUE))

  # ---- Analyser -------------------------------------------------------------
  output$tests <- renderTableau({
    a <- o(); d <- a$tab
    if(input$mode=="all"){
      d <- d[d$Test=="Pillai",]
      ac <- which(d$Effet==focus())
      d$Effet <- lib(d$Effet,a$noms)
      return(tableau(d[c("Effet","Valeur","F_approx","ddl1","ddl2","p","eta2_multi")],accent=ac))
    }
    d <- d[d$Effet==focus(),]
    tableau(d[c("Test","Valeur","F_approx","ddl1","ddl2","p","borne")])
  })
  output$noteRoy <- renderUI({
    d <- o()$tab; d <- d[d$Effet==focus()&d$Test=="Roy",]
    if(input$mode=="one"&&d$borne) div(class="alerte",strong("Attention à Roy. "),
noteRoy(d$p,length(axe()$lambda)))
  })
  # Précaution commune : ce que le type II teste n'est pas ce que montrent des
  # moyennes à poids égaux.
  avis2 <- function(suite="") renderUI({x <- avisTypeII(o(),focus()); if(!is.null(x)) div(class="alerte",style="margin-top:12px",strong("Type II et interactions. "),x,suite)})
  output$avisTest <- avis2()
  output$avisAxes <- avis2(" Les axes et les losanges de cet onglet suivent l’hypothèse de type II.")
  output$avisGeo <- avis2(" Ce graphique additionne des contributions à poids égaux. Ses flèches montrent donc l’effet au sens du type III. Les axes discriminants, eux, suivent le test de type II.")
  output$lecture <- renderText({
    a <- o(); t <- a$tab[a$tab$Test=="Pillai",]; k <- focus()
    sup <- t$Effet[vapply(t$Effet,function(e)all(facteurs(k)%in%facteurs(e))&&e!=k,logical(1))]
    act <- intersect(sup,t$Effet[t$p<.05])
    paste0(lib(k,a$noms),if(t$p[t$Effet==k]<.05)" est détecté par Pillai au seuil nominal de 5 %." else " n’est pas détecté par Pillai au seuil nominal de 5 %.",
      if(length(act)) paste0(" Interaction détectée à un ordre plus élevé : ",paste(lib(act,a$noms),collapse=", "),". Examinez-la avant de résumer cet effet par une moyenne.")
      else if(length(sup)) " Aucune interaction d’ordre plus élevé n’est détectée, ce qui ne prouve pas qu’il n’y en a pas."
      else " C’est l’effet de l’ordre le plus élevé dans ce plan. Commencez votre lecture par lui.",
      if(input$mode=="one")" Les quatre tests portent sur la même hypothèse.")
  })
  types <- reactive(comparerTypes(o()))
  output$types <- renderTableau(tableau(types(),accent=which(names(o()$axes)==focus())))
  output$typesTexte <- renderText({
    z <- types(); s <- z[-1]<.05
    x <- z$Effet[rowSums(s)%in%1:2]
    paste(if(length(x)) paste0("La décision au seuil de 5 % dépend du type pour : ",paste(x,collapse=", "),".") else "Les trois types mènent ici aux mêmes décisions au seuil de 5 %.",
      "Choisissez le type avant de voir les résultats, selon la question posée, et indiquez-le dans votre texte.")
  })
  output$uni <- renderTableau(axe()$uni)
  output$contexte <- renderText({req(input$focal%in%names(o()$g));paste("Le contexte indique :",paste(nomme(setdiff(names(o()$g),input$focal),o()$noms),collapse=" · "))})
  output$simple <- renderTableau({req(input$focal%in%names(o()$g));simples(o(),input$focal)})
  output$racines <- renderTableau({
    l <- axe()$lambda
    data.frame(Axe=seq_along(l),Racine=l,Part_pct=if(sum(l)>0)100*l/sum(l) else 0,Correlation=sqrt(l/(1+l)))
  })
  output$dimtxt <- renderText(paste0(lib(focus(),o()$noms)," · ",pluriel(length(axe()$lambda),"dimension possible","dimensions possibles"),". La part est la proportion de la somme des racines de cet effet."))
  output$structure <- renderTableau({
    a <- axe()
    z <- cbind(a$a,a$structure)
    colnames(z) <- c(paste0("Poids_",colnames(a$a)),paste0("Corr_",colnames(a$a)))
    data.frame(VD=colnames(o()$Y),z,row.names=NULL)
  })
  output$canon <- renderPlot(grapheCanon(o(),focus()),res=96,alt="Scores des observations sur les premières dimensions de l’effet choisi et centroïdes des groupes.")

  # ---- Missions -------------------------------------------------------------
  mission <- reactive(as.integer(input$mission))
  observeEvent(input$charger,{
    j <- mission()
    updateRadioButtons(session,"source",selected="sim")
    updateRadioButtons(session,"nf",selected=if(j==2)"3" else "2")
    for(id in LETTERS[1:3])updateNumericInput(session,id,value=2)
    updateNumericInput(session,"p",value=2)
    updateNumericInput(session,"n",value=20)
    updateNumericInput(session,"seed",value=2026)
    updateSliderInput(session,"desequilibre",value=if(j==4).6 else if(j==5).5 else 0)
    updateSelectInput(session,"distribution",selected="normale")
    updateSelectInput(session,"covariances",selected=if(j==5)"petites" else "egales")
    updateSliderInput(session,"rho",value=if(j==3)0 else .3)
    updateSelectInput(session,"profil",selected=if(j==3)"oppose" else "commun")
    for(i in 1:7)updateSliderInput(session,paste0("m",i),value=if(i==c(3,7,1,2,0)[j])c(.6,.65,.15,.8,0)[j] else 0)
    updateCheckboxInput(session,"theo",value=TRUE)
    updateSelectInput(session,"typeSC",selected="III")
    updateSelectInput(session,"horizontal",selected="A")
    updateSelectInput(session,"ligne",selected="B")
    x <- effets(if(j==2)3 else 2)
    updateSelectInput(session,"focus",choices=setNames(x,lib(x)),selected=c("A:B","A:B:C","A","A","A")[j])
    showNotification("Mission chargée. Suivez les boutons sous la question.",type="message")
  })
  output$question <- renderText(c("Examinez les profils, puis les tests de Pillai. Comment expliquer le croisement des courbes si les moyennes marginales théoriques sont toutes égales ?",
   "Comparez les deux panneaux de C. Que devient l’interaction A × B si vous faites la moyenne sur C ?",
   "Estimez la puissance pour A avec une corrélation de 0, puis de 0,80. Conservez les amplitudes et la graine.",
   "Dans la population, seul B a un effet. Comparez les moyennes marginales brutes de A1 et A2, puis les moyennes à poids égaux. Pourquoi le type I « détecte »-t-il A ?",
   "Dans la population, aucun effet n’existe, mais les petites cellules sont plus dispersées. Répétez le plan : à quelle fréquence Pillai se trompe-t-il ? Recommencez avec « Grandes cellules plus dispersées », puis avec un déséquilibre de 0.")[mission()])
  output$cheminMission <- renderUI(lapply(list(c("versProf","versTest"),c("versProf","versDecomp"),c("versPop","versProf"),c("versData","versTest"),c("versPost","versPop"))[[mission()]],
    function(id)actionButton(id,c(versProf="Voir les profils",versTest="Voir les tests",versDecomp="Voir la décomposition",versPop="Estimer la puissance",versData="Voir les moyennes marginales",versPost="Voir les postulats")[[id]],class="btn-outline-primary")))
  observeEvent(input$versProf,aller("explorer","exploreTabs","prof"))
  observeEvent(input$versPost,aller("explorer","exploreTabs","post"))
  observeEvent(input$allerDemo,aller("atelier","labTabs","lab"))
  observeEvent(input$versData,aller("explorer","exploreTabs","data"))
  observeEvent(input$versTest,aller("analyse","analyseTabs","test"))
  observeEvent(input$versDecomp,aller("analyse","analyseTabs","decomp"))
  observeEvent(input$versPop,aller("atelier","labTabs","pop"))
  output$solution <- renderText(c("Les différences de sens opposé se compensent en moyenne. Comparez A séparément à chaque niveau de B.",
   "Les deux interactions s’annulent dans la population quand on marginalise sur C. Le contraste triple mesure leur différence.",
   "La variance résiduelle de Y1 − Y2 vaut 2(1 − ρ). Quand ρ augmente, l’effet de signes opposés devient plus facile à détecter.",
   "A2 contient surtout des observations de B2, dont les moyennes sont plus élevées. La moyenne brute de A2 emprunte donc l’effet de B. En type I, A entre en premier dans le modèle et reçoit cette variation partagée. Les types II et III la retirent.",
   "La matrice d’erreur commune est dominée par les grandes cellules, peu dispersées. Elle sous-estime donc le bruit des petites, et les fausses alertes se multiplient bien au-delà de 5 %. Si les grandes cellules sont les plus dispersées, c’est l’inverse : le test ne rejette presque jamais, même quand un effet existe. À effectifs égaux, le risque reste proche de 5 %. C’est une des raisons de viser des cellules de même taille.")[mission()])
  outputOptions(output,"solution",suspendWhenHidden=FALSE)

  # ---- Modules --------------------------------------------------------------
  ex <- explorer(input,output,session,o,forme,focus)
  defisServer(input,output,session)
  demoServer(input,output,session)
  etudeServer(input,output,session,o)
  redactionServer(input,output,session,o,focus)
  module14 <- server14(input,output,session,o,focus,param,forme,type)
  aider(input,session,o,focus,ex,param,module14)
  output$rapport <- downloadHandler(function()"MANOVA_factorielle.html",function(file){
    a <- o()
    x <- input$horizontal; l <- input$ligne
    if(!(isTRUE(x%in%names(a$g))&&isTRUE(l%in%names(a$g))&&x!=l)){x <- "A";l <- "B"}
    writeLines(enc2utf8(rapportHTML(a,if(input$source=="sim")param(),input$focal,x,l)),file,useBytes=TRUE)
  })
}
