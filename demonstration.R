# « Pourquoi pas plusieurs ANOVA ? » : trois procédures, mêmes échantillons.
demoUI <- function() bloc("Démonstration · Une MANOVA ou plusieurs ANOVA ?",
  p("On répète 1 000 fois une petite étude (plan 2 × 2, 20 personnes par cellule) et on teste l’effet de A de trois façons sur les mêmes données. Les réglages du panneau de gauche ne changent pas."),
  p(strong("Prédisez d’abord : "),"laquelle des trois barres sera la plus haute ?"),
  fluidRow(column(6,selectInput("demoCas","Situation réelle",scenariosAnova,width="100%")),column(3,selectInput("demoP","Nombre de VD",c(2,4,6),selected=4)),
    column(3,br(),actionButton("demoGo","Lancer",class="btn-primary"))),
  uiOutput("demoSortie"))
demoServer <- function(input,output,session){
  r <- reactiveVal(NULL)
  observeEvent(input$demoGo,{
    p <- as.integer(input$demoP)
    r(withProgress(message="Répétition des 1 000 études",list(cas=input$demoCas,p=p,z=demoAnova(input$demoCas,p))))
  })
  actuel <- reactive({x <- r(); req(x,x$cas==input$demoCas,x$p==as.integer(input$demoP)); x})
  output$demoSortie <- renderUI({
    x <- r()
    if(is.null(x)||x$cas!=input$demoCas||x$p!=as.integer(input$demoP)) return(helpText("Lancez la démonstration pour cette situation."))
    tagList(plotOutput("demoPlot",height=270),div(class="status",textOutput("demoTexte")))
  })
  output$demoPlot <- renderPlot({
    x <- actuel(); z <- x$z
    z$Méthode <- factor(z$Méthode,levels=rev(z$Méthode))
    ggplot(z,aes(taux,Méthode))+geom_vline(xintercept=.05,linetype=2,colour=couleurs[4],linewidth=.8)+
      geom_col(fill=c("#9AA9B8",couleurs[1],couleurs[3]),width=.62)+geom_errorbar(aes(xmin=inf,xmax=sup),width=.18)+
      geom_text(aes(x=sup+.02,label=pc(taux)),hjust=0,size=5)+
      scale_x_continuous(limits=c(0,1.2),breaks=seq(0,1,.25),labels=function(v)paste(100*v,"%"))+
      labs(x=if(x$cas=="nul")"Études qui concluent à tort à un effet" else "Études qui détectent l’effet",y=NULL)+theme_app()
  },res=96,alt="Pourcentage de rejets pour trois procédures : ANOVA séparées sans correction, ANOVA avec Holm, MANOVA.")
  output$demoTexte <- renderText({
    x <- actuel(); t <- pc(x$z$taux)
    switch(x$cas,
     nul=sprintf("A n’a aucun effet : chaque rejet est une fausse alerte. Avec %d ANOVA sans correction, %s des études en produisent au moins une, au lieu des 5 %% annoncés. Holm (%s) et la MANOVA (%s) ramènent ce risque près de 5 %%. Ajoutez des VD et regardez la première barre monter.",x$p,t[1],t[2],t[3]),
     oppose=sprintf("A augmente certaines VD et en diminue d’autres, alors qu’elles varient normalement ensemble. Chaque ANOVA voit un petit effet noyé dans le bruit : %s de détection avec Holm. La MANOVA exploite la relation entre les VD et atteint %s. La première barre (%s) ne compte pas comme un avantage : sans correction, le risque de fausse alerte n’est plus maîtrisé.",t[2],t[3],t[1]),
     une=sprintf("A n’agit que sur une VD, et les autres n’apportent que du bruit. La MANOVA doit répartir son attention sur %d VD : %s de détection, contre %s pour les ANOVA avec Holm. %s La MANOVA n’est donc pas toujours plus puissante. Elle répond à une autre question : le profil change-t-il dans son ensemble ?",x$p,t[3],t[2],if(x$p==2)"Avec deux VD, l’écart est faible. Essayez-en six." else "L’écart se creuse à mesure que l’on ajoute des VD inutiles."))
  })
}
