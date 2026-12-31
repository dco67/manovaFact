# ---------------------------------------------------------------------------
# Textes des fenêtres d'aide. Ce fichier ne contient aucun calcul : vous pouvez
# modifier les phrases sans risque pour les analyses.
#
# Chaque fiche comprend :
#   titre      titre de la fenêtre
#   question   la question à laquelle l'écran répond
#   texte      l'explication en mots simples
#   exemple    un petit exemple chiffré
#   plus       (facultatif) formules et détails, repliés par défaut
#   ecran      « élément affiché » = « ce qu'il signifie »
#   erreur     les erreurs de lecture fréquentes (la première est la principale)
#   suite      l'étape suivante
#   chapitres  numéros des chapitres du manuel
#
# Le volet « Interpréter », qui dépend des données, se trouve dans aide.R et
# aide14.R.
# ---------------------------------------------------------------------------

# Adresse du manuel en ligne. Elle sert au bouton « Manuel » en haut de la page,
# à l'introduction et aux renvois des fenêtres d'aide. Laissée vide, le bouton
# disparaît et les fenêtres nomment les chapitres sans lien.
adresseManuel <- "https://dcstats.org/manovaFact/"

# Lien vers le manuel, ou vers une de ses pages. Rien ne s'affiche sans adresse.
lienManuel <- function(texte,page="",...) if(nzchar(adresseManuel))
  tags$a(href=paste0(sub("/+$","",adresseManuel),"/",page),target="_blank",rel="noopener",...,texte)

chapitresManuel <- list(
 "2"=c("L’étude des méthodes d’enseignement","02-etude-guidee"),
 "3"=c("Des moyennes aux vecteurs","03-vecteurs"),
 "4"=c("Ce que les deux notes ont en commun","04-covariances"),
 "5"=c("Du modèle factoriel aux matrices H et E","05-matrices-h-e"),
 "6"=c("Quatre façons de résumer un effet","06-criteres"),
 "7"=c("Quand les postulats sont fragiles","07-postulats"),
 "8"=c("Commencer par l’interaction","08-interactions"),
 "9"=c("Décomposer sans perdre la question","09-decomposition"),
 "10"=c("Vingt-sept abandons changent la question","10-plans-desequilibres"),
 "11"=c("Quelles notes contribuent à l’effet ?","11-suivis-et-intervalles"),
 "12"=c("Lire une direction","12-dimensions"),
 "13"=c("Prévoir les chances de détection","13-puissance"))

# Petit tableau de texte. Les colonnes de nombres sont alignées à droite.
tabAide <- function(z){
  num <- vapply(z,function(v)all(grepl("^([<≥] )?[+−]?[0-9]",v)&!grepl("[[:alpha:]]{2}",v)),logical(1))
  tags$div(class="scroll",tags$table(class="table table-sm tableau aide-tab",
    tags$thead(tags$tr(lapply(seq_along(z),function(j)tags$th(scope="col",class=if(num[j])"num",names(z)[j])))),
    tags$tbody(lapply(seq_len(nrow(z)),function(i)tags$tr(lapply(seq_along(z),function(j)tags$td(class=if(num[j])"num",as.character(z[[j]][i]))))))))
}

notices <- list()

# ---- Explorer · Données ---------------------------------------------------
notices$moy <- list(
 titre="Moyennes par cellule",
 question="Quel est le résultat moyen de chaque groupe ?",
 texte="Une cellule réunit les personnes placées dans les mêmes conditions, par exemple des exercices avec une rétroaction immédiate. On calcule la moyenne de chaque variable dépendante (VD) dans chaque cellule. Les moyennes d’une même cellule forment son profil moyen, aussi appelé centroïde.",
 exemple="Trois étudiants d’une même cellule obtiennent 60, 70 et 80 en compréhension, puis 50, 55 et 75 en rédaction. Les moyennes sont 70 et 60. Le centroïde de la cellule est donc le point (70 ; 60).",
 ecran=c(
  "Premières colonnes"="Les facteurs. Leur combinaison désigne la cellule.",
  "Colonne d’une VD"="La moyenne de cette VD dans la cellule, dans ses unités d’origine.",
  "Effectif"="Le nombre d’observations de la cellule. Avec peu d’observations, une moyenne est moins précise."),
 erreur=c("Comparer deux lignes qui diffèrent sur plusieurs facteurs, puis attribuer l’écart à un seul d’entre eux. Pour isoler un facteur, comparez deux lignes où lui seul change.",
  "Une moyenne ne dit rien de la dispersion. Deux cellules de même moyenne peuvent contenir des résultats très différents."),
 suite="Ouvrez Explorer → Profils pour voir ces moyennes sous forme de courbes.",
 chapitres=c(2,3))

notices$marg <- list(
 titre="Moyennes marginales",
 question="Que devient l’effet d’un facteur quand on fait la moyenne sur les autres ?",
 texte="Une moyenne marginale résume plusieurs cellules en une seule valeur. On peut la calculer de deux façons. À poids égaux, chaque cellule compte autant. Dans la moyenne brute, chaque observation compte autant : les grandes cellules pèsent donc davantage.",
 exemple="Avec les exercices, une cellule de 10 étudiants a une moyenne de 60. Une autre, de 30 étudiants, a une moyenne de 80. À poids égaux, on obtient (60 + 80) / 2 = 70. La moyenne brute vaut (10 × 60 + 30 × 80) / 40 = 75.",
 plus=tagList(p("Quand toutes les cellules ont le même effectif, les deux calculs donnent le même résultat."),
  p("Avec des effectifs inégaux, le test de type III compare les moyennes à poids égaux. Le type II compare des moyennes ajustées, dont les poids dépendent des effectifs.")),
 ecran=c(
  "Une ligne"="Une modalité de l’effet choisi en haut de la page. Si cet effet est une interaction, une combinaison de modalités.",
  "Colonne d’une VD"="La moyenne à poids égaux.",
  "… (brute)"="La moyenne de toutes les observations. Elle s’affiche seulement si les effectifs sont inégaux.",
  "… (type II)"="La moyenne ajustée que compare le type II. Elle s’affiche seulement si vous avez choisi ce type.",
  "Effectif"="Le nombre total d’observations réunies dans la ligne."),
 erreur=c("Résumer un facteur par sa moyenne alors que son effet change d’un groupe à l’autre. Un écart de +10 dans un groupe et de −10 dans l’autre donne une moyenne de 0. L’effet semble absent, alors qu’il est fort dans les deux groupes.",
  "Avec des effectifs inégaux, une différence entre moyennes brutes peut venir d’un autre facteur."),
 suite="Vérifiez dans Explorer → Profils que l’écart va partout dans le même sens. Testez ensuite l’effet dans Analyser → MANOVA.",
 chapitres=c(8,10))

notices$raw <- list(
 titre="Observations",
 question="À quoi ressemblent les données analysées ?",
 texte="Chaque ligne décrit une seule personne, ou plus généralement une unité statistique : les conditions qu’elle a reçues, puis ses résultats. Toutes les VD d’une ligne viennent de la même unité. C’est ce qui permet d’étudier leurs liens.",
 exemple="Une étudiante obtient 78 en compréhension. La moyenne de sa cellule est 72. Son résidu vaut 78 − 72 = +6 : elle se situe 6 points au-dessus de son groupe. Ces écarts individuels servent à mesurer la variation ordinaire entre personnes, celle que le test compare à l’effet étudié.",
 ecran=c(
  "Premières colonnes"="Les modalités reçues par l’unité, une colonne par facteur.",
  "Colonnes suivantes"="Les valeurs mesurées, une colonne par VD.",
  "100 premières lignes"="Le tableau montre seulement le début. L’analyse utilise toutes les lignes. Le bouton Données CSV, à gauche, les exporte toutes."),
 erreur=c("Inscrire la même personne sur plusieurs lignes. Les observations ne sont alors plus indépendantes et les valeurs p deviennent trompeuses. Il faut une ligne par unité.",
  "Les lignes peuvent être regroupées par cellule. Les premières ne représentent donc pas l’ensemble du plan."),
 suite="Vérifiez les effectifs et les moyennes dans la carte du haut, puis ouvrez Explorer → Profils.",
 chapitres=2)

# ---- Explorer · Profils ---------------------------------------------------
notices$profils <- list(
 titre="Profils d’interaction",
 question="L’effet d’un facteur est-il le même partout ?",
 texte="Chaque courbe suit une modalité d’un facteur. Des courbes parallèles indiquent que le facteur placé en abscisse a le même effet pour toutes. Des pentes différentes indiquent que son effet dépend de l’autre facteur. C’est ce qu’on appelle une interaction.",
 exemple="Avec une rétroaction différée, les exercices font gagner 2 points. Avec une rétroaction immédiate, ils en font gagner 8. L’interaction mesure la différence entre ces deux gains : 8 − 2 = 6 points. Si les gains étaient égaux, elle vaudrait 0.",
 ecran=c(
  "Axe horizontal"="Les modalités du facteur choisi dans Abscisse.",
  "Axe vertical"="La moyenne de la VD. Chaque VD a sa propre échelle : ne comparez pas les hauteurs d’une rangée à l’autre.",
  "Rangées et colonnes"="Une rangée par VD. S’il y a trois facteurs, une colonne par modalité du troisième.",
  "Courbes"="Une couleur par modalité du facteur choisi dans Courbes.",
  "Barres verticales"="L’intervalle de confiance à 95 % de chaque moyenne, prise isolément.",
  "Pointillés"="Les vraies moyennes de la population. Ils existent seulement en simulation."),
 erreur=c("Juger l’interaction d’après le croisement des courbes ou le chevauchement des barres. Une interaction peut exister sans que les courbes se croisent. Les barres, elles, concernent chaque moyenne et non la différence entre deux écarts. Seul le test de l’interaction répond à la question."),
 suite="Ouvrez Analyser → MANOVA et commencez par la ligne de l’interaction.",
 chapitres=8)

# ---- Explorer · Postulats -------------------------------------------------
notices$box <- list(
 titre="Covariances et normalité",
 question="Les cellules sont-elles aussi dispersées les unes que les autres, et sans observation très inhabituelle ?",
 texte="La MANOVA utilise une seule estimation de la variation ordinaire pour toutes les cellules. Il faut donc vérifier deux choses. Le test M de Box compare les covariances des cellules, c’est-à-dire leurs dispersions et les liens entre les VD. Le graphique repère les observations très éloignées de leur cellule.",
 exemple="Dans une cellule, les notes vont de 65 à 75. Dans une autre, elles vont de 40 à 100. Une dispersion moyenne décrirait mal les deux groupes.",
 plus=tagList(p(strong("Distance de Mahalanobis au carré. "),"Elle mesure l’éloignement d’une observation par rapport à la moyenne de sa cellule, en tenant compte de toutes les VD et de leurs liens. Si les données suivent une loi normale multivariée, ces distances suivent à peu près une loi du χ². Ses degrés de liberté égalent le nombre de VD."),
  p(strong("Pourquoi le seuil de 0,001 ? "),"Le test de Box réagit fortement aux écarts à la normalité. Avec le seuil habituel de 0,05, il donnerait l’alerte trop souvent.")),
 ecran=c(
  "M de Box"="L’écart global entre les covariances des cellules. Il vaut 0 quand elles sont toutes identiques.",
  "F et p"="M converti en test. L’app signale une hétérogénéité si p est inférieure à 0,001.",
  "Points"="Une observation chacun. Plus le point est haut, plus le profil de la personne est éloigné de celui de sa cellule.",
  "Droite en tirets"="La position attendue sous une loi normale multivariée."),
 erreur=c("Croire qu’une valeur p élevée prouve l’égalité des covariances. Avec de petites cellules, le test détecte mal les différences. Avec de très grandes cellules, il signale des différences sans importance.",
  "Ne retirez pas une observation pour la seule raison qu’elle est éloignée. Cherchez d’abord une erreur de saisie ou un incident pendant la collecte."),
 suite="Si les covariances semblent différentes, retenez la trace de Pillai, généralement la plus résistante des quatre. Elle ne corrige pas tout, surtout si les effectifs sont inégaux. Signalez cette limite dans votre texte.",
 chapitres=7)

notices$corr <- list(
 titre="Corrélations résiduelles",
 question="Deux mesures varient-elles ensemble à l’intérieur d’un même groupe ?",
 texte="Deux étudiants suivent le même enseignement dans les mêmes conditions et obtiennent pourtant des résultats différents. Celui qui dépasse la moyenne de sa cellule en compréhension la dépasse-t-il aussi en rédaction ? La corrélation résiduelle répond à cette question. Elle compare chaque personne à sa propre cellule, ce qui retire les différences entre les groupes.",
 exemple="Une personne obtient 78 et 61. Les moyennes de sa cellule sont 72 et 65. Ses écarts valent +6 et −4. Si, d’une personne à l’autre, les deux écarts vont surtout dans le même sens, la corrélation est positive. S’ils vont surtout en sens opposés, elle est négative.",
 plus=tagList(p("On calcule d’abord les résidus, c’est-à-dire les écarts de chaque personne à la moyenne de sa cellule. On réunit ensuite toutes les cellules, puis on calcule la corrélation de Pearson entre les deux colonnes de résidus."),
  p("Le carré de la corrélation donne la part de variation résiduelle que les deux mesures ont en commun.")),
 ecran=c(
  "Case de deux VD"="Leur corrélation résiduelle, entre −1 et +1. Le signe donne le sens du lien. La distance à 0 donne sa force.",
  "Diagonale"="Toujours 1, car chaque VD est parfaitement corrélée à elle-même.",
  "Les deux triangles"="Le même contenu, répété. Lisez-en un seul."),
 erreur=c("Confondre corrélation proche de zéro et indépendance. Ce coefficient décrit seulement les liens en ligne droite.",
  "Des VD presque redondantes, au-delà de 0,90 environ, rendent les dimensions et les poids instables. Demandez-vous si elles mesurent vraiment deux choses différentes."),
 suite="Dans Explorer → Données, comparez les moyennes des cellules sur ces deux mesures. Vont-elles dans le même sens que ce lien entre les personnes ?",
 chapitres=4)

# ---- Analyser · MANOVA ----------------------------------------------------
notices$tests <- list(
 titre="Tests multivariés",
 question="L’effet modifie-t-il l’ensemble des mesures, prises en même temps ?",
 texte="Une ANOVA examine une VD à la fois. La MANOVA compare des profils entiers et tient compte des liens entre les VD. Pour chaque effet, elle compare deux quantités : la variation due à l’effet et la variation ordinaire entre les personnes d’une même cellule.",
 exemple="Deux méthodes donnent les profils moyens (70 ; 60) et (75 ; 66). Les écarts sont de +5 et +6 points. Si les notes varient d’environ 2 points d’une personne à l’autre, ces écarts sont énormes. Si elles varient de 20 points, le hasard peut suffire à les expliquer. Le test fait cette comparaison sur les deux notes à la fois.",
 plus=tagList(
  p(strong("E, la variation résiduelle. "),"Pour chaque personne, on calcule les écarts à la moyenne de sa cellule. La diagonale de E contient la somme de leurs carrés pour chaque VD. Les autres cases contiennent les sommes de produits entre deux VD."),
  p(strong("H, la variation de l’effet. "),"C’est le même type de tableau, construit avec les écarts attribués à l’effet. Chaque effet a sa matrice H. Tous partagent la même matrice E."),
  p(strong("Les racines λ. "),"Une racine compare la variation de l’effet à la variation résiduelle dans une direction, c’est-à-dire pour une combinaison des VD. La première racine est le plus grand rapport possible. Ce sont les valeurs propres de E⁻¹H."),
  p(strong("Quatre façons de résumer les racines. ")),
  tags$ul(tags$li("Pillai additionne les λ / (1 + λ)."),
   tags$li("Wilks multiplie les 1 / (1 + λ). Il se rapproche de 0 quand l’effet augmente."),
   tags$li("Hotelling-Lawley additionne les λ. Les grandes racines y pèsent beaucoup."),
   tags$li("Roy retient seulement la plus grande racine.")),
  p(strong("Degrés de liberté de Pillai. "),"Le premier vaut le nombre de VD multiplié par les degrés de liberté de l’effet. Dans l’étude guidée, l’interaction donne 2 × 1 = 2. Le second vaut s × (ddl résiduels − nombre de VD + s), où s est le nombre de dimensions de l’effet. Ici, 1 × (156 − 2 + 1) = 155."),
  p(strong("Pourquoi une borne pour Roy ? "),"Roy choisit la meilleure direction après avoir vu les données. Le calcul habituel fait comme si elle avait été fixée d’avance. S’il y a plusieurs dimensions, la valeur p obtenue est donc trop petite.")),
 ecran=c(
  "Effet ou Test"="L’effet testé. En mode « Quatre tests », le critère appliqué à l’effet choisi.",
  "Valeur"="Le résumé de la séparation entre les groupes. Plus Pillai, Hotelling-Lawley ou Roy est grand, plus elle est nette. Pour Wilks, c’est l’inverse.",
  "F"="Le même résultat, converti pour obtenir une valeur p.",
  "ddl effet, ddl erreur"="Les degrés de liberté du F. Le premier dépend du nombre de VD et de modalités. Le second dépend surtout du nombre d’observations.",
  "p"="Si l’effet n’existait pas, la probabilité d’obtenir un résultat au moins aussi extrême. Le signe ≥ indique une borne pour Roy : la vraie valeur p est au moins aussi grande.",
  "η² partiel multivarié"="La taille de l’effet, de 0 à 1.",
  "Ligne en vert"="L’effet choisi en haut de la page."),
 erreur=c("Choisir, parmi les quatre tests, celui qui donne la plus petite valeur p. Décidez avant de regarder. Pillai convient à la plupart des situations.",
  "Un test significatif ne dit pas quelle VD change, dans quel sens, ni si l’écart compte en pratique.",
  "Une valeur p supérieure à 0,05 ne prouve pas l’absence d’effet."),
 suite="Lisez d’abord l’interaction. Si elle est détectée, descendez aux comparaisons simples. Sinon, lisez les effets principaux, puis les suivis univariés.",
 chapitres=c(6,8))

notices$types <- list(
 titre="Effectifs inégaux et sommes de carrés",
 question="Quand deux facteurs se chevauchent, auquel attribuer la variation ?",
 texte="Quand les cellules n’ont pas le même effectif, connaître un facteur peut renseigner en partie sur l’autre. Une partie des différences peut alors être attribuée à l’un ou à l’autre. Les types I, II et III font ce partage autrement, parce qu’ils répondent à des questions différentes.",
 exemple="Une nouvelle méthode est surtout utilisée dans l’école la plus forte. Ses élèves réussissent mieux. Est-ce grâce à la méthode ou à l’école ? L’écart brut mélange les deux.",
 plus=tagList(
  p("L’interaction qui réunit tous les facteurs donne le même résultat avec les trois types."),
  p(strong("Et si une interaction est présente ? "),"Le type II teste un effet principal en laissant de côté l’interaction qui le contient. Il compare une moyenne d’effets différents, dont les poids viennent des effectifs. Le type III compare aussi une moyenne, mais à poids égaux. Les deux peuvent se contredire. Décrivez alors plutôt les effets simples.")),
 ecran=c(
  "p · type I"="Le premier facteur reçoit toute la variation partagée. Le résultat dépend donc de l’ordre des facteurs.",
  "p · type II"="Chaque effet est ajusté pour les autres, sauf pour les interactions qui le contiennent.",
  "p · type III"="Chaque effet est ajusté pour tous les autres. On compare des moyennes à poids égaux.",
  "Ligne en vert"="L’effet choisi en haut de la page."),
 erreur=c("Regarder les trois colonnes, puis garder celle qui convient le mieux. C’est choisir son résultat. Fixez le type à l’avance, selon la question posée, et nommez-le dans votre texte."),
 suite="Dans Explorer → Données, comparez les moyennes brutes et les moyennes à poids égaux de cet effet.",
 chapitres=10)

notices$uni <- list(
 titre="Suivis univariés",
 question="Sur quelles mesures l’effet se voit-il, une par une ?",
 texte="Le test multivarié porte sur le profil entier. Les suivis reprennent ensuite chaque VD séparément, comme autant d’ANOVA. Plus on fait de tests, plus le risque de fausse alerte augmente. La correction de Holm relève donc les valeurs p pour en tenir compte.",
 exemple="Deux VD donnent p = 0,020 et p = 0,040. Holm multiplie la plus petite par 2, ce qui donne 0,040. La seconde reste à 0,040. Avec trois VD, la plus petite aurait été multipliée par 3.",
 plus=tagList(p(strong("η² partiel. "),"Pour chaque VD, on divise la variation de l’effet par la somme de cette variation et de la variation résiduelle. Dans les matrices, cela s’écrit Hjj / (Hjj + Ejj). Les autres effets du plan n’entrent pas dans ce calcul.")),
 ecran=c(
  "F"="Le rapport entre la variation de l’effet et la variation résiduelle, pour cette VD seulement.",
  "p"="La valeur p avant correction.",
  "p ajustée (Holm)"="La valeur à utiliser pour décider. Elle tient compte du nombre de VD testées.",
  "η² partiel"="La taille de l’effet sur cette VD, de 0 à 1."),
 erreur=c("Voir une contradiction quand le test multivarié est significatif et qu’aucune VD ne l’est. L’effet peut tenir à la combinaison des mesures, sans qu’aucune suffise à elle seule.",
  "F et η² ne donnent pas le sens de l’écart. Il faut revenir aux moyennes."),
 suite="Si l’effet choisi est une interaction détectée, descendez aux comparaisons simples. Sinon, décrivez le sens et la taille des écarts.",
 chapitres=11)

notices$simple <- list(
 titre="Comparaisons simples",
 question="Dans une situation donnée, deux modalités diffèrent-elles ?",
 texte="Quand il y a une interaction, un seul écart moyen ne suffit plus. On fixe donc le contexte, puis on compare deux modalités à l’intérieur de ce contexte. La comparaison porte sur toutes les VD à la fois.",
 exemple="On garde seulement les étudiants dont la rétroaction est immédiate. Parmi eux, on compare les exercices à l’exposé. On fait ensuite la même chose avec la rétroaction différée. On obtient deux réponses, une par contexte.",
 plus=tagList(p(strong("Le T² de Hotelling "),"étend le test t de Student à plusieurs VD. Il tient compte de leurs covariances, estimées à partir de toutes les cellules du plan."),
  p("On le convertit en F : F = T² × (ddl résiduels − nombre de VD + 1) / (nombre de VD × ddl résiduels).")),
 ecran=c(
  "Contexte"="La situation dans laquelle on compare. Le nom des facteurs fixés figure au-dessus du tableau.",
  "Contraste"="Les deux modalités comparées. « Exercices − Exposé » signifie : la moyenne des exercices moins celle de l’exposé.",
  "T²"="L’écart entre les deux profils, rapporté à la variation résiduelle et aux effectifs. Il est toujours positif : il ne donne pas le sens de l’écart.",
  "F et p"="T² converti en test, avant correction.",
  "p ajustée (Holm)"="La valeur à utiliser pour décider. Elle tient compte de toutes les lignes du tableau."),
 erreur=c("Conclure à une interaction parce qu’une comparaison est significative et l’autre non. Des valeurs p de 0,04 et de 0,06 décrivent presque la même situation. C’est le test de l’interaction qui compare les deux écarts."),
 suite="Ouvrez Analyser → Décomposition pour obtenir l’écart de chaque VD avec son intervalle de confiance.",
 chapitres=c(8,9))

# ---- Analyser · Décomposition ---------------------------------------------
notices$globalD <- list(
 titre="Du plan complet aux effets simples",
 question="Quelle question précise suis-je en train de poser ?",
 texte="Vous choisissez les facteurs à comparer, puis ceux que vous fixez à une modalité. Les facteurs qui restent sont résumés par une moyenne où chaque cellule compte autant. Le test répond à cette question précise, sur toutes les VD à la fois.",
 exemple="« Les exercices et l’exposé diffèrent-ils quand la rétroaction est immédiate ? » On compare les méthodes et on fixe la rétroaction. C’est un effet simple.",
 plus=tagList(p("La variation résiduelle vient du modèle complet. Même si la question porte sur deux cellules, elle est estimée avec toutes les cellules du plan. Le test y gagne en précision, à condition que les cellules soient aussi dispersées les unes que les autres.")),
 ecran=c(
  "Ordre de lecture"="Le facteur que vous comparez en premier, puis les suivants.",
  "Effet ou interaction"="La question posée. Le mot « selon » annonce un effet simple : un menu Fixer apparaît pour choisir le contexte.",
  "VD illustrée"="La VD montrée dans le graphique et dans le calcul. Le test, lui, porte toujours sur toutes les VD.",
  "Pillai, F, ddl, p"="Ces colonnes se lisent comme dans Analyser → MANOVA."),
 erreur=c("Croire que la paire choisie plus bas change ce test. Avec trois modalités ou plus, une paire illustre seulement une partie de la question globale.",
  "Essayer beaucoup de questions, puis rapporter seulement la plus favorable."),
 suite="Descendez au graphique et au calcul, puis à l’intervalle de confiance de chaque VD.",
 chapitres=9)

notices$calcul <- list(
 titre="Du graphique au calcul",
 question="D’où vient le nombre final ?",
 texte="Un effet est toujours une différence de moyennes. On soustrait d’abord deux moyennes. Pour une interaction de deux facteurs, on soustrait ensuite deux différences. Pour une interaction de trois facteurs, on soustrait encore les deux résultats obtenus.",
 exemple="Avec une rétroaction immédiate : 76 − 68 = 8. Avec une rétroaction différée : 68 − 66 = 2. L’interaction vaut 8 − 2 = 6.",
 ecran=c(
  "Points colorés"="Les cellules qui entrent dans le calcul. Les points gris n’y entrent pas.",
  "Étape"="Le niveau de la soustraction : 1 pour des moyennes, 2 pour des différences, 3 pour des différences de différences.",
  "Contexte"="La situation dans laquelle la soustraction est faite.",
  "Différence, Calcul, Résultat"="Ce que l’on soustrait, avec les nombres, puis la réponse. La dernière ligne donne le contraste final.",
  "Poids"="Dans la partie repliée. Un poids positif ajoute la cellule, un poids négatif la soustrait.",
  "Contribution"="Le poids multiplié par la moyenne. La somme de ces contributions redonne le résultat final."),
 erreur=c("Oublier le sens de la soustraction. « Exercices − Exposé = +8 » et « Exposé − Exercices = −8 » disent la même chose. Nommez toujours la modalité qui a la moyenne la plus élevée.",
  "Un calcul refait à partir des valeurs affichées peut différer sur la dernière décimale. L’app utilise les moyennes non arrondies."),
 suite="Refaites une fois le calcul à la main. Changez ensuite de VD illustrée et comparez les signes.",
 chapitres=9)

notices$hot <- list(
 titre="Contraste choisi",
 question="L’écart choisi dépasse-t-il la variation ordinaire, et avec quelle précision le connaît-on ?",
 texte="Le premier tableau teste l’écart sur toutes les VD à la fois. Le second donne, pour chaque VD, l’écart estimé et son intervalle de confiance à 95 %. Cet intervalle regroupe les valeurs de l’écart qui restent compatibles avec les données.",
 exemple="Un écart de +8 points a un intervalle de 3 à 13. L’écart est positif, mais son ampleur reste incertaine. Si l’intervalle allait de −1 à 17, on ne pourrait pas exclure l’absence d’écart.",
 plus=tagList(p("Chaque VD fournit une différence pondérée de moyennes. Leur covariance estimée est la covariance résiduelle multipliée par la somme des poids au carré, chacun divisé par l’effectif de sa cellule. Le T² compare ces différences à cette covariance.")),
 ecran=c(
  "T², F, ddl, p"="Le test de l’écart sur toutes les VD ensemble.",
  "Estimation"="L’écart observé pour chaque VD, dans ses unités. Son signe suit le sens de la soustraction choisie.",
  "IC 95 % inf. et sup."="Les limites de l’intervalle. Si elles ont le même signe, zéro est exclu pour cette VD, prise seule."),
 erreur=c("Prendre ces intervalles pour un test d’ensemble. Chacun concerne une seule VD, sans correction pour le nombre de VD.",
  "Essayer plusieurs contrastes jusqu’à en trouver un significatif. Le risque de fausse alerte augmente à chaque essai."),
 suite="Comparez les limites de l’intervalle à l’écart que vous jugez utile en pratique. Passez ensuite à l’onglet Rédaction.",
 chapitres=c(9,11))

# ---- Analyser · Dimensions ------------------------------------------------
notices$racines <- list(
 titre="Dimensions de l’effet",
 question="Quelle combinaison des mesures sépare le mieux les groupes ?",
 texte="Une dimension est une note composite. On multiplie chaque VD par un poids, puis on additionne. La première dimension est la combinaison qui sépare le mieux les groupes de l’effet choisi, compte tenu de la variation résiduelle. Les suivantes, s’il y en a, décrivent la séparation que la première laisse de côté.",
 exemple="Un groupe gagne 5 points en compréhension et en perd 5 en rédaction. La moyenne des deux notes ne change pas. La différence « compréhension − rédaction », elle, change de 10 points. C’est cette combinaison qui révèle l’effet.",
 plus=tagList(p(strong("Racine λ. "),"Le long de l’axe, elle compare la variation due à l’effet à la variation résiduelle."),
  p(strong("Corrélation canonique. "),"Elle vaut √(λ / (1 + λ)). Elle ramène la racine entre 0 et 1."),
  p(strong("Nombre de dimensions. "),"C’est le plus petit de deux nombres : le nombre de VD et les degrés de liberté de l’effet. Un facteur à deux modalités n’a donc qu’une dimension.")),
 ecran=c(
  "Axe"="Le numéro de la dimension, de la plus forte à la plus faible.",
  "Racine"="La force de la séparation sur cet axe. Zéro signifie aucune séparation.",
  "Part (%)"="La place de cet axe parmi ceux du même effet.",
  "Corrélation canonique"="La force de l’axe, de 0 à 1.",
  "Points"="Une personne chacun. Seul l’effet choisi est conservé : les autres effets ont été retirés.",
  "Losanges"="Les centres des groupes. Plus ils sont éloignés par rapport à l’étalement des points, plus l’effet est net."),
 erreur=c("Prendre la part pour une force. Un effet minuscule obtient 100 % s’il n’a qu’une dimension. La force se lit dans la racine et dans la corrélation canonique.",
  "Le côté gauche ou droit d’un axe est arbitraire. Seules les distances entre les groupes comptent."),
 suite="Descendez à Coefficients et structure pour trouver un nom à cette dimension.",
 chapitres=12)

notices$structure <- list(
 titre="Poids et corrélations de structure",
 question="Que mesure cette dimension ?",
 texte="Pour nommer une dimension, on cherche les VD qui lui ressemblent le plus. Les corrélations de structure répondent à cette question. Les poids, eux, servent à calculer la note composite. Ils indiquent ce que chaque VD ajoute une fois les autres prises en compte.",
 exemple="Une dimension est corrélée à 0,90 avec la rédaction et à 0,20 avec la compréhension. Elle reflète surtout la rédaction.",
 ecran=c(
  "Poids · axe 1"="Le nombre qui multiplie la VD. Il dépend de ses unités : ne comparez pas les poids de VD mesurées sur des échelles différentes.",
  "Structure · axe 1"="La corrélation entre la VD et la dimension, à l’intérieur des cellules. Elle va de −1 à +1. On s’arrête souvent aux valeurs supérieures à 0,30 en valeur absolue."),
 erreur=c("Nommer la dimension d’après les poids. Deux VD très corrélées peuvent recevoir des poids de signes opposés alors qu’elles accompagnent toutes deux la dimension.",
  "Le signe d’un axe est arbitraire. Si tous les signes s’inversent, l’interprétation reste la même."),
 suite="Revenez au graphique et décrivez les groupes avec le nom que vous avez choisi.",
 chapitres=12)

# ---- Explorer · Géométrie -------------------------------------------------
notices$geo <- list(
 titre="Géométrie des effets",
 question="Comment les effets déplacent-ils les groupes ?",
 texte="Vous choisissez deux VD, une par axe. Chaque cellule devient un point, placé selon ses deux moyennes. On part de la moyenne générale, la même pour toutes les cellules. Chaque effet ajoute ensuite un déplacement. La somme de ces déplacements redonne la position de la cellule.",
 exemple="La moyenne générale en compréhension est de 70. Dans une cellule, la méthode ajoute 3 points, la rétroaction 2 points et l’interaction 1 point. La moyenne de cette cellule vaut donc 70 + 3 + 2 + 1 = 76.",
 plus=tagList(
  p(strong("Ellipse de dispersion. "),"Elle décrit les personnes. Sous une loi normale, elle contient environ 95 % des observations de la cellule. Sa forme vient de la covariance commune à toutes les cellules."),
  p(strong("Ellipse de confiance. "),"Elle décrit la précision du centre. Elle utilise la correction de Hotelling et rétrécit quand l’effectif augmente."),
  p(strong("Axes discriminants. "),"Ce sont les directions qui séparent le mieux les groupes pour l’effet choisi. Ils sont calculés avec les deux VD affichées seulement. Ils peuvent donc différer des axes de l’onglet Dimensions. Même un effet nul dans la population peut montrer un axe dans un échantillon.")),
 ecran=c(
  "Losanges"="Les centres des cellules. Leurs numéros sont ceux du tableau replié sous le graphique.",
  "Contributions à additionner"="Cochez ou décochez un effet pour l’ajouter ou le retirer. Les centres se déplacent aussitôt.",
  "Vecteurs"="Le déplacement dû à l’effet choisi en haut de la page. La flèche part du centre sans cet effet et arrive au centre avec cet effet.",
  "Ellipses"="Dispersion : où se trouvent les personnes. Confiance : où peut se trouver la vraie moyenne.",
  "Observations"="Une personne par point.",
  "Contribution X, contribution Y"="Dans le tableau, la longueur de la flèche sur chaque axe, avec son signe."),
 erreur=c("Juger un effet d’après le chevauchement des ellipses de dispersion. Elles décrivent les personnes, pas la précision des moyennes. Deux groupes très mélangés peuvent avoir des moyennes nettement différentes.",
  "Deux centres confondus sur ce graphique peuvent s’écarter sur une autre VD."),
 suite="Cliquez sur « Isoler l’effet choisi », puis ajoutez les autres effets un à un. Vérifiez ensuite l’effet dans Analyser → MANOVA.",
 chapitres=c(3,5,12))

# ---- Laboratoire · Population et puissance --------------------------------
notices$dec <- list(
 titre="Effet réel et décision du test",
 question="Le test a-t-il eu raison ?",
 texte="Dans une vraie recherche, on ne connaît pas la population. Ici, vous l’avez réglée avec les curseurs. On peut donc comparer la décision du test à la vérité. Le test peut se tromper de deux façons : signaler un effet qui n’existe pas, ou laisser passer un effet qui existe.",
 exemple=tagList(p("Un détecteur de fumée qui sonne sans incendie commet une erreur de type I. S’il reste muet pendant un incendie, il commet une erreur de type II."),
  tabAide(data.frame("Dans la population"=c("L’effet est nul","L’effet existe"),"Le test rejette"=c("Erreur de type I","Bonne décision"),"Le test ne rejette pas"=c("Bonne décision","Erreur de type II"),check.names=FALSE))),
 ecran=c(
  "Amplitude"="La taille de l’effet que vous avez réglée, en écarts types. Zéro signifie aucun effet.",
  "Population"="La vérité : « Effet nul » ou « Effet présent ».",
  "Pillai et p"="Le résultat du test dans cet échantillon.",
  "Décision"="Rejet si p est inférieure à 0,05, non-rejet sinon.",
  "Bilan"="La comparaison entre la décision et la vérité."),
 erreur=c("Lire un non-rejet comme une preuve d’absence. L’effet peut exister et passer inaperçu, surtout s’il est faible ou si l’échantillon est petit.",
  "Un seul échantillon ne mesure aucun risque. Il faut répéter l’étude."),
 suite="Cliquez plusieurs fois sur « Nouvel échantillon » et observez les décisions qui changent. Descendez ensuite à la carte « Que se passe-t-il si on recommence ? ».",
 chapitres=13)

notices$rep <- list(
 titre="Répéter pour estimer un risque",
 question="Si l’on recommençait l’étude, à quelle fréquence le test détecterait-il l’effet ?",
 texte="L’app refait l’étude des dizaines de fois, avec la même population et les mêmes effectifs. Elle compte les rejets. Si l’effet n’existe pas, leur fréquence estime le risque de type I, qui devrait rester proche de 5 %. Si l’effet existe, elle estime la puissance, c’est-à-dire la probabilité de le détecter.",
 exemple="Sur 250 études simulées, 200 détectent un effet qui existe. La puissance estimée est de 200 / 250 = 80 %. Les 50 autres études le manquent : le risque de type II est donc estimé à 20 %.",
 plus=tagList(p(strong("Comparer deux réglages. "),"Gardez la même graine et le même nombre de répétitions. Changez un seul paramètre. L’app réutilise alors les mêmes numéros de graine, ce qui rend la comparaison plus nette."),
  p("Deux lancements aux mêmes réglages donnent exactement le même résultat. Ils ne comptent donc pas comme deux séries indépendantes.")),
 ecran=c(
  "Rejets, Tirages"="Le nombre d’études qui détectent l’effet, sur le nombre d’études simulées.",
  "Quantité"="Ce que la fréquence estime : le risque de type I si l’effet est nul, la puissance s’il existe.",
  "Fréquence"="Les rejets divisés par les tirages.",
  "IC inf. et sup."="La précision de cette fréquence. Plus il y a de tirages, plus l’intervalle est étroit.",
  "Erreurs, Type"="Le nombre de décisions fausses et leur nature."),
 erreur=c("Confondre tirages et participants. Des tirages plus nombreux rendent l’estimation plus précise. Ils n’augmentent pas la puissance. Pour cela, il faut plus de participants, un effet plus fort ou moins de variation entre les personnes.",
  "Un seuil de 5 % par effet ne garantit pas 5 % pour l’ensemble. Plus on teste d’effets, plus une fausse alerte devient probable."),
 suite="Changez un seul réglage, par exemple n par cellule. Relancez, puis comparez dans « Vos derniers lancements ».",
 chapitres=13)

notices$ecart <- list(
 titre="Moyennes vraies et moyennes observées",
 question="De combien une moyenne observée peut-elle s’écarter de la vraie ?",
 texte="La simulation fixe la vraie moyenne de chaque cellule. La moyenne observée, elle, change à chaque échantillon. L’intervalle de confiance à 95 % tient compte de cette fluctuation. Si l’on recommençait l’étude un grand nombre de fois, environ 95 % des intervalles contiendraient la vraie moyenne.",
 exemple="La vraie moyenne vaut 0,50. Un premier échantillon donne 0,38 et un deuxième 0,61. Aucun des deux ne contient d’erreur de calcul : c’est la fluctuation normale d’un échantillon à l’autre.",
 plus=tagList(p("À la moyenne observée, on ajoute et on soustrait le quantile à 97,5 % de la loi de Student multiplié par l’erreur type. L’erreur type est la racine carrée de la variance résiduelle divisée par l’effectif de la cellule. Les degrés de liberté valent le nombre total d’observations moins le nombre de cellules.")),
 ecran=c(
  "Croix noire"="La vraie moyenne, celle de la population.",
  "Point"="La moyenne observée dans cet échantillon.",
  "Barre"="L’intervalle de confiance à 95 %. Sa couleur indique s’il contient la vraie moyenne.",
  "Écart"="Dans le tableau replié, la moyenne observée moins la vraie.",
  "Covariance de population"="La diagonale contient les variances à l’intérieur des cellules. Les autres cases contiennent les covariances entre VD.",
  "Covariance résiduelle estimée"="Les mêmes quantités, calculées à partir de l’échantillon."),
 erreur=c("Dire qu’il y a 95 % de chances que la vraie moyenne se trouve dans cet intervalle précis. Il la contient ou il ne la contient pas. Les 95 % décrivent la méthode, répétée sur un grand nombre d’échantillons.",
  "Chaque intervalle porte sur une seule cellule. Avec plusieurs cellules, il est courant que l’un d’eux manque sa cible."),
 suite="Augmentez n par cellule dans le panneau de gauche et regardez les barres raccourcir.",
 chapitres=13)

# ---- Page d'introduction : quatre notions utiles ---------------------------
reperes <- function() tagList(
 p(strong("Cellule et centroïde. "),"Une cellule regroupe les personnes ayant les mêmes modalités de tous les facteurs. Si ses moyennes en compréhension et en rédaction sont 72 et 65, son centroïde est le point (72, 65)."),
 p(strong("Résidu. "),"Pour une personne qui obtient 78 et 61, on soustrait ces moyennes. Le couple de résidus vaut (+6, −4). Cette personne se situe au-dessus de sa cellule sur la première mesure et au-dessous sur la seconde."),
 p(strong("Effet et erreur. "),"Comparer deux méthodes revient à comparer leurs profils moyens. Pour juger de l’importance statistique de l’écart, on tient compte de la dispersion des personnes autour du centroïde de leur cellule et de l’effectif."),
 p(strong("Direction. "),"Si les deux scores augmentent ensemble, leur moyenne peut bien distinguer les méthodes. Si l’un augmente et l’autre baisse, leur différence peut mieux les distinguer. On appelle combinaison linéaire une somme de scores multipliés chacun par un poids."))
