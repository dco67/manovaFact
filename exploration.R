# Met à jour une liste en gardant le choix courant s'il existe encore.
majListe <- function(session,input,id,choix,defaut=choix[[1]]){
  ancien <- isolate(input[[id]])
  updateSelectInput(session,id,choices=choix,selected=if(length(ancien)&&all(ancien%in%choix)) ancien else defaut)
}
# « forme » ne change que si les facteurs, leurs modalités ou les VD
# changent. Un nouvel échantillon conserve donc tous les choix de l'onglet.
explorer <- function(input,output,session,o,forme,focus){
  noms <- reactive(forme()$noms)
  observeEvent(forme(),{
    s <- forme()
    opts <- if(length(s$niveaux)==2)c("AB","BA") else c("ABC","ACB","BAC","BCA","CAB","CBA")
    majListe(session,input,"ordre",setNames(opts,vapply(strsplit(opts,""),function(v)paste(nomme(v,s$noms),collapse=" → "),character(1))))
    majListe(session,input,"reponse",setNames(as.character(seq_along(s$vd)),s$vd))
  })
  ordre <- reactive({
    req(input$ordre)
    x <- strsplit(input$ordre,"")[[1]]
    req(setequal(x,names(forme()$niveaux)))
    x
  })
  etapes <- function(f){
    v <- c("1","12","1/2")
    n <- nomme(f,noms())
    lab <- c(paste(n[1],"marginal"),paste(n[1],"×",n[2]),paste(n[1],"selon",n[2]))
    if(length(f)==3){
      v <- c("1","12","123","12/3","1/2","1/23")
      lab <- c(lab[1:2],paste(n,collapse=" × "),paste(lab[2],"selon",n[3]),lab[3],paste(lab[3],"et",n[3]))
    }
    setNames(v,lab)
  }
  cibleFocus <- reactiveVal(NULL)
  observeEvent(list(ordre(),noms()),{
    v <- etapes(ordre())
    voulu <- cibleFocus(); cibleFocus(NULL)
    updateSelectInput(session,"etape",choices=v,selected=if(isTRUE(voulu%in%v)) voulu else if(isTRUE(input$etape%in%v)) input$etape else "12")
  })
  # Changer l'effet en haut de la page ramène ici sur cet effet.
  # (Un nouvel échantillon recalcule focus() sans le changer : on l'ignore.)
  dernier <- reactiveVal(NULL)
  observeEvent(focus(),{
    if(identical(focus(),dernier())) return()
    dernier(focus())
    f <- facteurs(focus())
    tous <- names(forme()$niveaux)
    cible <- paste(c(f,setdiff(tous,f)),collapse="")
    pas <- paste(seq_along(f),collapse="")
    if(identical(cible,input$ordre)) updateSelectInput(session,"etape",selected=pas) else {
      cibleFocus(pas); updateSelectInput(session,"ordre",selected=cible)
    }
  })
  indices <- reactive({
    req(input$etape)
    id <- lapply(strsplit(strsplit(input$etape,"/",fixed=TRUE)[[1]],""),as.integer)
    req(max(unlist(id))<=length(ordre()))
    id
  })
  output$conditions <- renderUI({
    if(length(indices())<2)return(NULL)
    niv <- forme()$niveaux
    fluidRow(lapply(indices()[[2]],function(i){
      l <- niv[[ordre()[i]]]; vieux <- isolate(input[[paste0("fix",i)]])
      column(6,selectInput(paste0("fix",i),paste("Fixer",nomme(ordre()[i],noms())),l,selected=if(isTRUE(vieux%in%l)) vieux else l[1]))
    }))
  })
  output$paires <- renderUI({
    niv <- forme()$niveaux
    fluidRow(lapply(indices()[[1]],function(i){
      lev <- niv[[ordre()[i]]]
      v <- combn(seq_along(lev),2)
      ch <- setNames(apply(v,2,paste,collapse=""),paste(lev[v[2,]],"−",lev[v[1,]]))
      vieux <- isolate(input[[paste0("pair",i)]])
      column(4,selectInput(paste0("pair",i),paste("Différence sur",nomme(ordre()[i],noms())),ch,selected=if(isTRUE(vieux%in%ch)) vieux else ch[[1]]))
    }))
  })
  d <- reactive({
    f <- ordre()
    ix <- indices()
    pairs <- fixes <- vector("list",length(f))
    for(i in ix[[1]]){
      v <- input[[paste0("pair",i)]]
      req(v)
      pairs[[i]] <- as.integer(strsplit(v,"")[[1]])
      req(max(pairs[[i]])<=o()$niveaux[[f[i]]])
    }
    if(length(ix)>1)for(i in ix[[2]]){
      h <- input[[paste0("fix",i)]]
      req(h,h%in%levels(o()$cells[[f[i]]]))
      fixes[[i]] <- h
    }
    decomposer(o(),f,pairs,input$etape,fixes)
  })
  j <- reactive({req(input$reponse);i <- as.integer(input$reponse);req(i<=ncol(o()$Y));i})
  output$cible <- renderText(titreD(d(),noms()))
  output$globalD <- renderTableau(d()$omnibus)
  output$verdictD <- renderText(paste("Au seuil de 5 %,",if(d()$omnibus$p<.05)"le test détecte une différence multivariée pour cet effet." else "les données ne permettent pas de conclure à un effet multivarié."))
  output$hot <- renderTableau(d()$contrast)
  output$intervalles <- renderTableau(d()$detail)
  output$lectureD <- renderText(paste0("Pour ",colnames(o()$Y)[j()],", le contraste vaut ",ch(d()$detail$Estimation[j()]),unite(o()),". Le test conjoint des VD donne ",ptexte(d()$contrast$p),"."))
  output$calcul <- renderTableau(calculD(d(),j(),noms()))
  output$poids <- renderTableau({
    x <- d()
    i <- x$w!=0
    tableau(data.frame(x$cells[i,,drop=FALSE],n=x$n[i],Poids=x$w[i],Moyenne=x$means[i,j()],Contribution=x$w[i]*x$means[i,j()]),noms())
  })
  output$lignes <- renderTableau({
    x <- d()
    i <- head(which(x$w[o()$id]!=0),100)
    tableau(data.frame(Ligne=i,o()$g[i,x$ordre,drop=FALSE],o()$Y[i,,drop=FALSE],check.names=FALSE),noms(),donnees=TRUE)
  })
  output$plotD <- renderPlot({
    x <- d(); n <- noms()
    z <- data.frame(a=x$cells[[1]],b=x$cells[[2]],
       c=if(ncol(x$cells)>2) factor(modalite(x$ordre[3],x$cells[[3]],n),levels=modalite(x$ordre[3],levels(x$cells[[3]]),n)) else "Plan à deux facteurs",
       y=x$means[,j()],w=x$w)
    sel <- z[z$w!=0,]
    ggplot(z,aes(a,y,group=b))+geom_line(colour="#becbd0",linewidth=.8)+geom_point(colour="#becbd0",size=3)+
      facet_wrap(~c,nrow=1)+labs(x=nomme(x$ordre[1],n),y=colnames(x$means)[j()],colour=nomme(x$ordre[2],n))+
      scale_colour_manual(values=setNames(couleurs[seq_len(nlevels(z$b))],levels(z$b)))+scale_y_continuous(labels=virgule)+theme_app()+
      geom_line(data=sel,aes(colour=b),linewidth=1.2)+geom_point(data=sel,aes(colour=b),size=4.5)
  },res=96,alt="Moyennes des cellules, avec en couleur celles qui entrent dans le contraste choisi.")
  list(d=d,j=j)
}
