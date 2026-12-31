server14 <- function(input,output,session,o,focus,param,forme,type){
  observeEvent(forme(),{
    v <- forme()$vd
    for(k in c("gx","gy","pvd")){
      val <- input[[k]]
      updateSelectInput(session,k,choices=v,selected=if(isTRUE(val%in%v))val else v[if(k=="gy")2 else 1])
    }
  })
  observeEvent(forme(),{
    x <- effets(length(forme()$niveaux))
    updateCheckboxGroupInput(session,"terms",choices=setNames(x,lib(x,forme()$noms)),selected=x,inline=TRUE)
  })
  observeEvent(input$source,{
    updateSelectInput(session,"gmode",choices=if(input$source=="sim")c("Observés"="obs","Population"="pop") else c("Observés"="obs"),selected="obs")
  })
  observeEvent(input$isoler,updateCheckboxGroupInput(session,"terms",selected=focus()))
  observeEvent(input$tout,updateCheckboxGroupInput(session,"terms",selected=names(o()$axes)))
  output$coupe <- renderUI({
   s <- forme()
   if(length(s$niveaux)==3){
    l <- s$niveaux$C
    old <- isolate(input$coupeC)
    # Au-delà de 16 cellules, le graphique devient illisible : on montre d'abord une seule modalité.
    selectInput("coupeC",paste("Filtrer",s$noms[["C"]]),c("Tout afficher"="0",setNames(seq_along(l),l)),
      selected=if(isTRUE(old%in%as.character(0:length(l)))) old else if(prod(lengths(s$niveaux))>16) "1" else "0")
   }
  })
  pop <- reactive({
    req(!is.null(o()$mu))
    composantes(o(),TRUE)
  })
  obs <- reactive(composantes(o()))
  sigma <- reactive({
    p <- param()
    S <- (diag(1-p$rho,p$p)+p$rho)*sum(o()$sd^2*(1-1/o()$n[o()$id]))/o()$df
    dimnames(S) <- list(colnames(o()$Y),colnames(o()$Y))
    S
  })
  geo <- reactive({
    a <- o()
    vars <- c(input$gx,input$gy)
    req(length(vars)==2,all(vars%in%colnames(a$Y)))
    validate(need(vars[1]!=vars[2],"Choisissez deux VD différentes pour tracer le plan."))
    popmode <- identical(input$gmode,"pop")&&!is.null(a$mu)
    b <- if(popmode)pop() else obs()
    eff <- focus()
    items <- intersect(input$terms,names(b$termes))
    actif <- eff%in%items
    T <- b$termes[[eff]][,vars,drop=FALSE]
    M <- Reduce('+',b$termes[items],init=b$base)[,vars,drop=FALSE]
    centre <- b$base[1,vars]
    S <- if(popmode)sigma()[vars,vars] else (a$E/a$df)[vars,vars]
    dimnames(S) <- NULL
    vis <- rep(TRUE,nrow(M))
    if(ncol(a$g)==3 && isTRUE(as.integer(input$coupeC)>0) && as.integer(input$coupeC)<=nlevels(a$g$C))
       vis <- as.integer(b$g$C)==as.integer(input$coupeC)
    z <- data.frame(Cellule=seq_len(nrow(M)),Groupe=b$g$A,X=M[,1],Y=M[,2],
                    DX=T[,1],DY=T[,2],visible=vis,row.names=NULL)
    pts <- NULL
    if(!popmode){
      y <- M[b$id,,drop=FALSE]+a$R[,vars,drop=FALSE]
      pts <- data.frame(X=y[,1],Y=y[,2],Groupe=a$g$A)[vis[b$id],,drop=FALSE]
    }
    H <- if(popmode) hypothese(a$proj[[eff]],a$muCell,a$n) else a$axes[[eff]]$H
    dimnames(H) <- list(colnames(a$Y),colnames(a$Y))
    axes <- directions14(S,H[vars,vars])
    ic <- identical(input$ell,"ic")
    complet <- length(items)==length(b$termes)
    ellipse <- if(!ic||(!popmode&&complet)) ellipse14(S,1)
    rayon <- if(!ic) rep(sqrt(qchisq(.95,2)),nrow(M)) else sqrt(2*a$df*qf(.95,2,a$df-1)/(a$df-1)/b$n)
    all <- b$M[,vars,drop=FALSE]
    reach <- sqrt(diag(S))*2.5
    bornes <- rbind(all,M,M-T,centre-reach,centre+reach)
    if(!is.null(ellipse)&&"ellipse"%in%input$layers){
      e <- outer(rayon,apply(abs(ellipse),2,max))
      bornes <- rbind(bornes,M+e,M-e)
    }
    if(!is.null(pts)&&"points"%in%input$layers)bornes <- rbind(bornes,as.matrix(pts[1:2]))
    list(z=z,points=pts,centre=centre,vars=vars,axes=axes,ellipse=ellipse,rayon=rayon,nomA=a$noms[["A"]],noms=a$noms,actif=actif,eff=eff,
      complet=complet,items=items,ic=ic,pop=popmode,grille=b$g,bornes=bornes,
      ratio=.58*diff(range(bornes[,1]))/diff(range(bornes[,2])))
  })
  output$gplot <- renderPlot(dessiner14(geo(),input$layers),res=96,alt="Centres des cellules sur deux VD, avec ellipses et flèches représentant l’effet choisi.")
  output$gtable <- renderTableau({
    d <- geo();z <- d$z
    tableau(data.frame(z["Cellule"],d$grille,z[c("X","Y","DX","DY")])[z$visible,],c(d$noms,X=d$vars[1],Y=d$vars[2]))
  })
  output$gtexte <- renderText({
    d <- geo()
    paste(if(d$pop)"Population" else "Échantillon","· Moyenne générale",if(length(d$items))paste("+",paste(lib(d$items,d$noms),collapse=" + ")) else "seule",
          "·",if(d$actif)paste("Contribution étudiée :",lib(d$eff,d$noms)) else paste(lib(d$eff,d$noms),"est exclu. Cochez-le pour afficher ses vecteurs."))
  })
  output$gleg <- renderText({
    d <- geo();l <- input$layers
    paste("Losanges = centres. Les couleurs indiquent",paste0(d$nomA,"."),
     if("vect"%in%l&&d$actif)"Les flèches partent du centre sans l’effet choisi et aboutissent au centre avec cet effet.",
     if("ellipse"%in%l)if(is.null(d$ellipse))"Pour les IC, choisissez Observés et Tout inclure." else if(d$ic)"IC bivariés ponctuels des moyennes. Plus une cellule est petite, plus son ellipse est grande." else "Dispersion normale à covariance commune.",
     if("points"%in%l)if(d$pop)"Les observations individuelles sont réservées à l’échantillon." else if(!d$complet)"Points ajustés aux seuls effets cochés." else "Points observés.",
     if("axes"%in%l)if(ncol(d$axes)==0)"Aucune direction discriminante identifiable sur cette paire." else paste(ncol(d$axes),"direction(s) de l’effet choisi sur les deux VD, en tirets puis en pointillés."),
     "Graduations propres à chaque VD. Les angles à l’écran dépendent des échelles.")
  })
  observeEvent(input$cas17,{
    updateRadioButtons(session,"nf",selected="2")
    for(id in c("A","B","p"))updateNumericInput(session,id,value=2)
    updateNumericInput(session,"n",value=20)
    updateNumericInput(session,"seed",value=17)
    updateSliderInput(session,"desequilibre",value=0)
    updateSelectInput(session,"distribution",selected="normale")
    updateSelectInput(session,"covariances",selected="egales")
    updateSelectInput(session,"profil",selected="varie")
    updateSliderInput(session,"rho",value=.30)
    for(i in 1:7)updateSliderInput(session,paste0("m",i),value=if(i==2).1 else 0)
    updateCheckboxInput(session,"reveler",value=FALSE)
    updateSelectInput(session,"focus",selected="A")
  })
  observeEvent(input$tirer,updateNumericInput(session,"seed",value=input$seed%%10000000+1))
  dec <- reactive({req(!is.null(o()$mu));decisions14(o(),param())})
  output$pseed <- renderText({req(input$source=="sim");paste("Graine",param()$graine,"· Les paramètres de population restent fixes lors d’un nouveau tirage.")})
  output$decisions <- renderTableau({
    z <- dec()
    if(!isTRUE(input$reveler))z <- z[c("Effet","Pillai","p","Décision")]
    z
  })
  output$decisionTexte <- renderText({
    d <- dec()
    if(!isTRUE(input$reveler))return("Les valeurs p seules ne permettent pas de savoir quelles décisions sont erronées. Révélez la population pour comparer les décisions aux effets simulés.")
    paste("Sur",nrow(d),"effets testés,",sum(d$Bilan=="Erreur de type I"),"erreur(s) de type I et",sum(d$Bilan=="Erreur de type II"),"de type II. Un seul tirage ne mesure pas leur probabilité.",
      if(any(d$Population=="Hypothèse pondérée fausse"))"Avec des effectifs inégaux, le type II teste des moyennes pondérées. Une interaction peut alors rendre fausse l’hypothèse d’un effet principal dont l’amplitude est nulle. Le type III n’a pas ce comportement.")
  })
  tabm <- reactive({
    j <- input$pvd
    req(j,j%in%colnames(o()$Y))
    a <- pop();b <- obs()
    ic <- qt(.975,o()$df)*sqrt(o()$E[j,j]/o()$df/b$n)
    m <- b$M[,j];mu <- a$M[,j]
    data.frame(Cellule=seq_along(m),a$g,n=b$n,Population=mu,Estimation=m,Écart=m-mu,
     Borne_inf=m-ic,Borne_sup=m+ic,Couverture=ifelse(abs(m-mu)<=ic,"Oui","Non"),row.names=NULL)
  })
  output$ptab <- renderTableau(tabm())
  output$pplot <- renderPlot({
    x <- tabm()
    ggplot(x,aes(Cellule,Estimation))+geom_linerange(aes(ymin=Borne_inf,ymax=Borne_sup,colour=Couverture),linewidth=.85)+
      geom_point(aes(colour=Couverture),size=2.6)+geom_point(aes(y=Population),shape=4,size=3.2,stroke=1.2)+
      scale_colour_manual(values=c(Oui="#24746C",Non="#BB462D"))+labs(y=input$pvd,colour="L’IC couvre μ",subtitle="Croix noire = moyenne vraie  •  Point = moyenne observée\nBarre = IC ponctuel à 95 %")+
      (if(nrow(x)<=8) scale_x_continuous(breaks=x$Cellule,labels=do.call(paste,c(lapply(x[names(o()$g)],as.character),sep="\n"))) else
        scale_x_continuous(breaks=if(nrow(x)<=16)x$Cellule else pretty(x$Cellule,10)))+scale_y_continuous(labels=virgule)+
      theme_app()+theme(legend.position="bottom")
  },res=96,alt="Moyennes vraies et moyennes observées de chaque cellule, avec leurs intervalles de confiance.")
  output$ptexte <- renderText({
    t <- tabm()
    paste(sum(t$Couverture=="Oui"),"intervalles sur",nrow(t),"couvrent la moyenne vraie. Les 95 % décrivent la procédure sur des tirages répétés pour une cellule donnée.")
  })
  output$sigma <- renderTableau(tableau(data.frame(VD=colnames(o()$Y),sigma(),check.names=FALSE),donnees=TRUE))
  output$sighat <- renderTableau(tableau(data.frame(VD=colnames(o()$Y),o()$E/o()$df,check.names=FALSE),donnees=TRUE))
  histo <- reactiveVal(NULL)
  passes <- reactiveVal(list())
  observeEvent(input$repet,{
    req(input$source=="sim",input$nbrep%in%c("50","100","250","500"))
    pars <- param()
    B <- as.integer(input$nbrep)
    t <- withProgress(message="Répétition du plan complet",repetitions14(pars,B,function(x)setProgress(x),type()))
    histo(list(pars=pars,B=B,t=t,type=type()))
    passes(head(c(list(list(pars=pars,B=B,t=t)),passes()),6))
  })
  actuel <- reactive({
    r <- histo()
    if(input$source=="sim"&&!is.null(r)&&identical(param(),r$pars)&&identical(type(),r$type)&&isTRUE(r$B==as.integer(input$nbrep)))r$t else NULL
  })
  output$repstat <- renderText(if(is.null(actuel()))"Lancez les répétitions pour les réglages courants." else "Pour un effet nul, la fréquence des rejets estime le risque de type I. Pour un effet présent, elle estime la puissance.")
  # Garde les derniers lancements, pour comparer deux réglages.
  output$historique <- renderUI({
    x <- Filter(function(r)lib(focus())%in%r$t$Effet,passes())
    if(input$source!="sim"||length(x)<2) return(NULL)
    ligne <- function(r){
      t <- r$t[r$t$Effet==lib(focus()),]; q <- r$pars
      data.frame(Fréquence=t$Fréquence,Quantité=t$Quantité,"n / cellule"=q$n,Déséquilibre=fr(q$desequilibre,1),Covariances=c(egales="égales",petites="petites + dispersées",grandes="grandes + dispersées")[[q$covariances]],
        Distribution=c(normale="normale",asymetrique="asymétrique",extremes="valeurs extrêmes")[[q$distribution]],Corrélation=fr(q$rho,2),Tirages=r$B,check.names=FALSE)
    }
    tagList(h5(paste("Vos derniers lancements ·",lib(focus()))),div(class="scroll",tableau(do.call(rbind,lapply(x,ligne)),donnees=TRUE,accent=1)),helpText("Le plus récent est en haut. Comparez les réglages qui ont changé."))
  })
  output$reptab <- renderTableau({z <- actuel(); if(!is.null(z)) tableau(z,accent=which(z$Effet==lib(focus())))})
  list(geo=geo,dec=dec,tabm=tabm,actuel=actuel)
}
