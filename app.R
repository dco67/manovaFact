# MANOVA factorielle · version 2.2
# Plans complets à deux ou trois facteurs fixes, équilibrés ou non.
library(shiny)
library(bslib)
library(ggplot2)
for(module in c("moteur.R","affichage.R","importation.R","decomposition.R","aide_textes.R","aide.R","exploration.R","panneau.R",
                "modeles14.R","panels14.R","graph14.R","serveur14.R","aide14.R","defis.R","redaction.R","etude.R","demonstration.R","accueil.R"))
  source(module,local=TRUE,encoding="UTF-8")

couleurs <- c("#2F5C9E","#C8601F","#2C7A4B","#A8383F")
eff <- c("A","B","AB","C","AC","BC","ABC")
def <- c(.3,.15,.55,0,0,0,0)
niveau <- function(k) numericInput(k,k,2,min=2,max=4,step=1)
reglage <- function(i) sliderInput(paste0("m",i),paste(strsplit(eff[i],"")[[1]],collapse=" × "),-1,1,def[i],step=.05)
bloc <- function(t,...,aide=NULL) card(card_header(div(class="entete",span(t),boutons(aide))),card_body(...),fill=FALSE)
tbl <- function(id) div(class="scroll",uiOutput(id))
choix <- function(id,label) selectInput(id,label,NULL)

ui <- page_sidebar(
 title=h1(class="bslib-page-title navbar-brand titre-app",span("MANOVA factorielle · 2.2"),lienManuel("📖 Manuel",class="btn btn-light lien-manuel")),window_title="MANOVA factorielle",lang="fr",
 theme=bs_theme(version=5,bootswatch="flatly",font_scale=1.08,secondary="#50606f",success="#136b5b","link-color"="#0f5c4e"),
 fillable=FALSE,
 sidebar=sidebar(width=350,
   radioButtons("source","Données",c("Étude guidée"="etude","Simulation"="sim","Fichier CSV"="csv")),
   conditionalPanel("input.source=='etude'",etudeUI()),
   conditionalPanel("input.source=='sim'",
    accordion(open="🗂 Structure du plan",multiple=TRUE,
     accordion_panel("🗂 Structure du plan",
      radioButtons("nf","Facteurs croisés",c("Deux"="2","Trois"="3"),inline=TRUE),
      tags$strong("Modalités par facteur"),
      fluidRow(column(4,niveau("A")),column(4,niveau("B")),column(4,conditionalPanel("input.nf=='3'",niveau("C")))),
      fluidRow(column(6,numericInput("p","VD",3,2,6)),column(6,numericInput("n","n / cellule",30,8,200))),
      sliderInput("desequilibre","Déséquilibre des cellules",0,.6,0,step=.1),
      helpText("À 0, toutes les cellules ont le même effectif. Au-delà, certaines grossissent, d’autres rétrécissent, et A et B deviennent associés."),
      numericInput("seed","Graine",2026,1,10000000),
      actionButton("draw","Nouvel échantillon",class="btn-primary w-100")),
     accordion_panel("⚙️ Effets simulés",
      selectInput("profil","Profil des effets",c("Directions variées"="varie","Même direction"="commun","Signes alternés"="oppose")),
      helpText("Amplitude signée en écarts types résiduels. Zéro supprime l’effet théorique."),
      lapply(1:3,reglage),conditionalPanel("input.nf=='3'",lapply(4:7,reglage))),
     accordion_panel("🔗 Corrélations",
      sliderInput("rho","Corrélation résiduelle commune",-.15,.9,.3,step=.05),
      helpText("Variances résiduelles unitaires. La borne négative convient à six VD.")),
     accordion_panel("⚠️ Postulats",
      selectInput("covariances","Covariances des cellules",c("Égales"="egales","Petites cellules plus dispersées"="petites","Grandes cellules plus dispersées"="grandes")),
      helpText("Écart type doublé dans les cellules visées. L’effet sur les tests apparaît surtout quand les effectifs sont inégaux."),
      selectInput("distribution","Forme des distributions",c("Normale"="normale","Asymétrique"="asymetrique","Avec valeurs extrêmes"="extremes")),
      helpText("Puis allez voir Explorer → Postulats et Laboratoire → Population et puissance.")))),
   conditionalPanel("input.source=='csv'",
    actionButton("exemple","Charger l’exemple fourni",class="btn-primary w-100"),
    helpText("Ou importez votre propre fichier :"),
    fileInput("file",NULL,accept=c(".csv",".txt"),buttonLabel="Parcourir…",placeholder="Aucun fichier"),
    div(class="lecture",textOutput("lu")),
    selectizeInput("fac","Facteurs, dans l’ordre A, B, C",NULL,multiple=TRUE,options=list(maxItems=3,placeholder="Deux ou trois colonnes")),
    selectizeInput("vd","Variables dépendantes (VD)",NULL,multiple=TRUE,options=list(maxItems=6,placeholder="De deux à six colonnes")),
    helpText("Une ligne par unité indépendante. Les effectifs peuvent être inégaux. Les lignes incomplètes sont retirées et comptées."),
    tags$details(tags$summary("Format du fichier"),
     selectInput("sep","Séparateur",c("Détection automatique"="auto","Point-virgule"=";","Virgule"=",","Tabulation"="tab")),
     selectInput("decimal","Décimales",c("Détection automatique"="auto","Point"=".","Virgule"=",")))),
   hr(),
   downloadButton("export","Données CSV"),downloadButton("rapport","Rapport HTML")),
 tags$head(tags$style(HTML("
 .entete,.aides{display:flex;gap:6px;align-items:center;flex-wrap:wrap;justify-content:space-between}
 .lecture-aide details{padding:12px;background:#f1f6f8;border-radius:8px}.lecture-aide summary{font-weight:bold;color:#22506a;margin-bottom:8px}
 .lecture-aide{max-height:68vh;overflow:auto}.modal-body .tab-pane{padding:14px 6px;font-size:1.12rem;line-height:1.6}
 .lecture-aide .question{font-size:1.22rem;font-weight:600;color:#0f5c4e}
 .lecture-aide .exemple{background:#eff8f6;border-left:5px solid #136b5b;border-radius:0 8px 8px 0;padding:12px 16px 2px;margin:16px 0}
 .lecture-aide .modele{background:#fdf8e8;border-left:5px solid #b98a1d;border-radius:0 8px 8px 0;padding:12px 16px 2px;margin:18px 0 10px}
 .lecture-aide .piege{background:#fdf4ea;border-left:5px solid #b5651d;border-radius:0 8px 8px 0;padding:12px 16px 2px;margin-bottom:16px}
 .lecture-aide .ecran dt{color:#223f58;margin-top:12px}.lecture-aide .ecran dt:first-child{margin-top:0}.lecture-aide .ecran dd{margin:2px 0 0;padding-bottom:10px;border-bottom:1px solid #dfe7ec}
 .lecture-aide .help-block{font-size:1rem}.lecture-aide .scroll{max-height:none}
 .aide-tab{font-size:1.04rem}.lecture-aide .aide-tab th,.lecture-aide .aide-tab td{padding:.4rem .6rem}.aide-tab td{white-space:normal}.aide-tab td.num{white-space:nowrap}
 .titre-app{display:flex;justify-content:space-between;align-items:center;gap:10px 20px;flex-wrap:wrap;width:100%;margin-right:0}
 .lien-manuel{font-weight:600;font-size:1.08rem;color:#0f5c4e;white-space:nowrap}
 .card-header{font-size:1.08rem;font-weight:600;color:#223f58;background:#eef4f7}
 .nav-link{font-weight:600;color:#0f5c4e}.nav-tabs{margin-bottom:14px}
 .nav-pills{gap:4px;margin:0 0 14px}.nav-pills .nav-link{padding:6px 12px}.nav-pills .nav-link.active{background:#136b5b;color:#fff}
 .scroll{overflow:auto;max-height:480px}
 .tableau{white-space:nowrap;width:auto;margin-bottom:.8rem}.tableau th,.tableau td{padding:.4rem .8rem}
 .tableau thead th{position:sticky;top:0;background:#eef4f7;color:#223f58}.tableau .num{text-align:right;font-variant-numeric:tabular-nums}
 .tableau tr.accent td{background:#e3f3ef;font-weight:600}
 .fil{border-left:5px solid #b98a1d;background:#fdf8e8;padding:12px 14px 4px;margin-bottom:14px;border-radius:0 8px 8px 0}.fil summary{font-weight:600;color:#6b4e08;margin-bottom:8px}
 .fil-carte{background:#fdf8e8;border-radius:8px;padding:12px 14px;margin-bottom:10px}.fil-carte ul{padding-left:20px}
 .appro{font-size:.76rem;font-weight:600;background:#e6ebf0;color:#3d4f60;border-radius:10px;padding:2px 8px;margin-left:4px}.nav-link.active .appro{background:#e3f3ef;color:#0f5c4e}
 .hero{background:#20394f;color:white;padding:22px 26px;border-radius:12px;margin-bottom:16px}
 .hero h3{color:#fff}.hero p{margin:0;font-size:1.1rem}.hero p+p{margin-top:10px}
 .status{border-left:5px solid #136b5b;background:#eff8f6;padding:12px;margin-bottom:14px}
 .alerte{border-left:5px solid #b5651d;background:#fdf4ea;padding:12px;margin-bottom:14px}
 .barre{position:sticky;top:-24px;z-index:20;display:flex;gap:10px 28px;flex-wrap:wrap;align-items:center;border-left:5px solid #136b5b;background:#eff8f6;padding:10px 14px;margin-bottom:14px;box-shadow:0 2px 6px rgba(32,57,79,.12)}
 .barre .form-group{margin:0;display:flex;align-items:center;gap:8px;width:auto!important}.barre label{margin:0;font-weight:600;white-space:nowrap}
 .barre .selectize-control{min-width:270px;margin:0}.barre .shiny-input-container{width:auto!important}
 @media(max-width:600px){.barre .form-group{flex-wrap:wrap}.barre .selectize-control{min-width:0;width:240px}}
 .help-block{color:#4a5a68;font-size:.94rem}.lecture{color:#0f5c4e;font-size:.94rem;margin-bottom:10px}
 .progress-bar{font-size:0!important}
 .radio-inline,.checkbox-inline{margin-right:16px}
 .sidebar .form-group{margin-bottom:10px}.card{margin-bottom:14px}
 .etapes button{margin:4px 6px 4px 0}
 summary{cursor:pointer}.irs-grid-text{font-size:.72rem!important}.irs-single,.irs-min,.irs-max{font-size:.82rem!important}
 "))),
 div(class="barre",div(textOutput("etat")),
  conditionalPanel("input.tabs!='intro' && !(input.tabs=='atelier' && input.labTabs=='pred')",choix("focus","Effet à étudier")),
  conditionalPanel("output.inegal=='oui' && input.tabs!='intro'",selectInput("typeSC","Sommes de carrés",c("Type III"="III","Type II"="II")))),
 uiOutput("avis"),
 navset_tab(id="tabs",
  accueilUI(),
  nav_panel("📊 Explorer",value="explorer",navset_pill(id="exploreTabs",
  nav_panel("📊 Données",value="data",fil("data"),
   bloc("Moyennes et effectifs par cellule",aide="moy",tbl("moy")),
   bloc("Moyennes marginales de l’effet choisi",aide="marg",tbl("marg"),textOutput("margTexte")),
   bloc("Données · 100 premières observations",aide="raw",tbl("raw"))),
  nav_panel("📈 Profils",value="prof",fil("prof"),
   bloc("Interactions entre facteurs",aide="profils",
    fluidRow(column(4,choix("horizontal","Abscisse")),column(4,choix("ligne","Courbes")),
     column(4,conditionalPanel("input.source=='sim'",checkboxInput("theo","Afficher la population",FALSE)))),
    plotOutput("profils",height="auto"),
    helpText("Une colonne par modalité du troisième facteur, le cas échéant. Les barres indiquent les IC ponctuels à 95 % calculés avec la variance résiduelle commune. Les pointillés représentent la population simulée."))),
  nav_panel("🔎 Postulats",value="post",fil("post"),
   bloc("Covariances et normalité",aide="box",textOutput("box"),uiOutput("boxInegal"),plotOutput("qq",height=400),
    p("Les distances de Mahalanobis des résidus, corrigées pour le levier, sont comparées aux quantiles du χ². Une courbure ou quelques points isolés invitent à examiner les observations. Ce tracé est descriptif.")),
   bloc("Corrélations résiduelles",aide="corr",tbl("corr"),p("L’indépendance se justifie par le protocole de collecte. Aucun de ces diagnostics ne peut la vérifier."))),
  geometrieUI())),
  nav_panel("🔬 Analyser",value="analyse",navset_pill(id="analyseTabs",
  nav_panel("🔬 MANOVA",value="test",fil("test"),
   bloc("Tests multivariés",aide="tests",radioButtons("mode",NULL,c("Pillai · tous les effets"="all","Quatre tests · effet choisi"="one"),inline=TRUE),tbl("tests"),uiOutput("noteRoy"),textOutput("lecture"),uiOutput("avisTest")),
   conditionalPanel("output.inegal=='oui'",bloc("Effectifs inégaux · le choix du type",aide="types",
    p("Valeurs p de Pillai selon trois façons de répartir la variation que les facteurs se partagent."),tbl("types"),textOutput("typesTexte"))),
   bloc("Suivis univariés de l’effet choisi",aide="uni",tbl("uni"),p("Holm ajuste les valeurs p sur les VD de cet effet. L’êta carré partiel est calculé séparément pour chacune.")),
   bloc("Comparaisons simples multivariées",aide="simple",choix("focal","Comparer les modalités de"),textOutput("contexte"),tbl("simple"),
    p("Chaque comparaison utilise le T² de Hotelling avec la covariance résiduelle du modèle complet. Holm couvre toutes les paires et tous les contextes du facteur choisi."))),
  panneau(),
  nav_panel(tagList("🎯 Dimensions",span(class="appro","approfondissement")),value="axes",fil("axes"),
   bloc("Dimensions propres à l’effet choisi",aide="racines",textOutput("dimtxt"),tbl("racines"),plotOutput("canon",height=420),
    p("Les points représentent la contribution de l’effet choisi plus les résidus. Les autres effets ont été retirés. Les losanges indiquent les centroïdes ajustés."),uiOutput("avisAxes")),
   bloc("Coefficients et structure",aide="structure",tbl("structure"),p("Les poids définissent les axes. Les coefficients de structure sont les corrélations entre les VD résiduelles et les scores résiduels. Le signe d’un axe est arbitraire."))))),
  nav_panel("🧪 Laboratoire",value="atelier",navset_pill(id="labTabs",
  defisUI(),
  nav_panel("🧭 Missions et démonstration",value="lab",
   bloc("Choisir une mission",
    radioButtons("mission","Expérience",c("Une interaction sans effets principaux"="1","Une interaction qui change de sens"="2","Corrélation et puissance"="3","Des effectifs inégaux qui trompent"="4","Des postulats qui ne tiennent pas"="5"),width="100%"),
    p("Charger une mission remplace les réglages de simulation."),
    actionButton("charger","Charger la mission",class="btn-primary"),hr(),
    p(strong(textOutput("question",inline=TRUE))),
    div(class="etapes",uiOutput("cheminMission")),
    tags$details(tags$summary("Piste d’interprétation"),textOutput("solution"))),
   demoUI()),
  populationUI())),
  redactionUI()
 ))
source("serveur.R",local=TRUE,encoding="UTF-8")
shinyApp(ui,server)
