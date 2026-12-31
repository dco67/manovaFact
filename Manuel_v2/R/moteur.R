# ---------------------------------------------------------------------------
# Moteur de calcul. Plans complets à effets fixes, équilibrés ou non.
# Toute l'analyse repose sur trois quantités par cellule : l'effectif n, le
# vecteur des moyennes M et la matrice d'erreur commune E.
# ---------------------------------------------------------------------------
stopif <- function(x,s) if(isTRUE(x)) stop(s,call.=FALSE)
facteurs <- function(k) strsplit(k,":",fixed=TRUE)[[1]]
effets <- function(nf) if(nf==2) c("A","B","A:B") else c("A","B","C","A:B","A:C","B:C","A:B:C")
# Noms réels des facteurs (les calculs utilisent A, B et C).
nomme <- function(x,noms=NULL) if(is.null(noms)) x else unname(noms[x])
lib <- function(x,noms=NULL) vapply(strsplit(x,":",fixed=TRUE),function(v)paste(nomme(v,noms),collapse=" × "),character(1))
# « A1 » se suffit à lui-même. « Individuel » a besoin du nom de son facteur.
modalite <- function(f,niveau,noms=NULL){
  f <- nomme(f,noms)
  ifelse(startsWith(as.character(niveau),f),as.character(niveau),paste(f,"=",niveau))
}

# ---- Simulation -----------------------------------------------------------
# desequilibre = 0 donne des cellules égales. Une valeur positive gonfle les
# cellules où A et B sont élevés (ou faibles) ensemble et réduit les autres.
# A et B deviennent alors associés.
# distribution : « normale », « asymetrique » (exponentielle) ou « extremes »
# (5 % des unités quatre fois plus dispersées). La covariance reste celle visée.
# covariances : « egales », ou écart type doublé dans les « petites » ou les
# « grandes » cellules (celles que le déséquilibre réduit ou gonfle).
population <- function(k,n,p,rho,intensites,profil="varie",desequilibre=0,distribution="normale",covariances="egales"){
  niveaux <- setNames(k,LETTERS[seq_along(k)])
  grille <- expand.grid(lapply(niveaux,seq_len))
  z <- lapply(grille,function(x) (x-mean(x))/sqrt(mean((x-mean(x))^2)))
  mu <- matrix(0,nrow(grille),p)
  for(i in seq_along(intensites)){
    v <- strsplit(names(intensites)[i],"",fixed=TRUE)[[1]]
    if(!all(v %in% names(grille))) next
    poids <- switch(profil,commun=rep(1,p),oppose=(-1)^(0:(p-1)),
                    varie=cos((seq_len(p)-.5)*pi*((i-1)%%p)/p))
    mu <- mu + intensites[i]*outer(Reduce('*',z[v]),poids/sqrt(mean(poids^2)))
  }
  motif <- z$A*z$B/max(abs(z$A*z$B))
  effectifs <- pmax(2L,as.integer(round(n*(1+desequilibre*motif))))
  sd <- 1+(if(covariances=="petites") motif< -1e-9 else if(covariances=="grandes") motif>1e-9 else rep(FALSE,length(motif)))
  id <- rep(seq_len(nrow(grille)),effectifs)
  g <- data.frame(lapply(names(grille),function(f)factor(paste0(f,grille[[f]][id]),levels=paste0(f,seq_len(niveaux[[f]])))))
  names(g) <- names(grille)
  list(g=g,mu=mu[id,,drop=FALSE],racine=chol(diag(1-rho,p)+rho),sd=sd[id],distribution=distribution)
}
tirer <- function(pop,graine){
  set.seed(graine)
  N <- nrow(pop$mu); p <- ncol(pop$mu)
  Z <- switch(pop$distribution,normale=rnorm(N*p),asymetrique=rexp(N*p)-1,
    extremes={z <- rnorm(N*p); z*ifelse(runif(N)<.05,4,1)/sqrt(1.75)})
  Y <- pop$mu+(matrix(Z,ncol=p)%*%pop$racine)*pop$sd
  colnames(Y) <- paste0("Y",seq_len(ncol(Y)))
  Y
}
simuler <- function(k,n,p,rho,graine,intensites,profil="varie",desequilibre=0,distribution="normale",covariances="egales"){
  pop <- population(k,n,p,rho,intensites,profil,desequilibre,distribution,covariances)
  list(g=pop$g,Y=tirer(pop,graine),mu=pop$mu,sd=matrix(pop$sd))
}

# ---- Hypothèses -----------------------------------------------------------
# Une base orthonormée par effet, calculée sur les cellules pondérées par
# racine(n). Type I : ajusté pour les termes précédents. Type II : pour tous
# les termes qui ne contiennent pas l'effet. Type III : pour tous les autres.
blocsEffets <- function(grille,niveaux){
  ef <- effets(length(niveaux))
  blocs <- lapply(ef,function(k){
    X <- matrix(1,nrow(grille),1)
    for(f in facteurs(k)){
      h <- contr.sum(niveaux[[f]])[as.integer(grille[[f]]),,drop=FALSE]
      X <- do.call(cbind,lapply(seq_len(ncol(h)),function(j)X*h[,j]))
    }
    X
  })
  setNames(blocs,ef)
}
projections <- function(grille,niveaux,n,type="III"){
  ef <- effets(length(niveaux))
  blocs <- blocsEffets(grille,niveaux)
  w <- sqrt(n)
  sortie <- lapply(seq_along(ef),function(i){
    autres <- switch(type,
      I=seq_len(i-1),
      II=which(!vapply(ef,function(k)all(facteurs(ef[i])%in%facteurs(k)),logical(1))),
      III=setdiff(seq_along(ef),i))
    base <- cbind(rep(1,nrow(grille)),do.call(cbind,blocs[autres]))*w
    qr.Q(qr(qr.resid(qr(base),blocs[[i]]*w)))
  })
  setNames(sortie,ef)
}
# Matrice qui remplace les moyennes de cellules par celles du modèle réduit de
# type II : l'effet k et tous les termes qui ne le contiennent pas.
modeleReduit <- function(grille,niveaux,n,k){
  ef <- effets(length(niveaux))
  garde <- ef[vapply(ef,function(e)e==k||!all(facteurs(k)%in%facteurs(e)),logical(1))]
  X <- cbind(rep(1,nrow(grille)),do.call(cbind,blocsEffets(grille,niveaux)[garde]))
  Q <- qr.Q(qr(X*sqrt(n)))
  (Q%*%t(Q*sqrt(n)))/sqrt(n)
}
hypothese <- function(q,M,n) crossprod(crossprod(q,M*sqrt(n)))
# Contributions des effets aux moyennes, chaque cellule recevant le même poids.
contributions <- function(grille,niveaux,M){
  termes <- lapply(effets(length(niveaux)),function(k){
    P <- matrix(1,nrow(M),nrow(M))
    for(f in names(niveaux)){
      j <- as.integer(grille[[f]])
      K <- 1/niveaux[[f]]
      P <- P * if(f%in%facteurs(k)) (outer(j,j,"==")-K) else K
    }
    P%*%M
  })
  setNames(termes,effets(length(niveaux)))
}
# Quatre critères et leur approximation F. Pour Roy, le F est une borne
# supérieure dès que s > 1 : la valeur p affichée est alors une borne inférieure.
criteres <- function(l,p,q,ddl){
  s <- min(p,q)
  l <- l[seq_len(s)]
  m <- (abs(p-q)-1)/2
  u <- (ddl-p-1)/2
  V <- sum(l/(1+l)); W <- prod(1/(1+l)); U <- sum(l); R <- l[1]
  r <- ddl-(p-q+1)/2
  t <- if(p^2+q^2-5>0) sqrt((p^2*q^2-4)/(p^2+q^2-5)) else 1
  d2 <- r*t-(p*q-2)/2
  x <- data.frame(Test=c("Pillai","Wilks","Hotelling-Lawley","Roy"),Valeur=c(V,W,U,R),
    F_approx=c((2*u+s+1)/(2*m+s+1)*V/(s-V),(W^(-1/t)-1)*d2/(p*q),2*(s*u+1)*U/(s^2*(2*m+s+1)),(ddl-max(p,q)+q)*R/max(p,q)),
    ddl1=c(s*(2*m+s+1),p*q,s*(2*m+s+1),max(p,q)),
    ddl2=c(s*(2*u+s+1),d2,2*(s*u+1),ddl-max(p,q)+q))
  x$p <- pf(x$F_approx,x$ddl1,x$ddl2,lower.tail=FALSE)
  x$borne <- x$Test=="Roy" & s>1
  x$eta2_multi <- c(V/s,1-W^(1/s),(U/s)/(1+U/s),R/(1+R))
  x
}
pillai <- function(H,E,q,ddl){
  p <- ncol(E); s <- min(p,q)
  V <- sum(diag(solve(E+H,H)))
  d1 <- s*max(p,q); d2 <- s*(ddl-p+s)
  Fv <- d2/d1*V/(s-V)
  c(V=V,F=Fv,ddl1=d1,ddl2=d2,p=pf(Fv,d1,d2,lower.tail=FALSE))
}

# ---- Test M de Box --------------------------------------------------------
# Approximation F de Box (1949). L'indicateur « fiable » vient d'une
# calibration par simulation : au-delà d'une correction c1 de 0,25, le test
# peut rejeter trop souvent même si toutes les covariances sont égales.
# « statut » distingue quatre situations :
#   "effectif"  une cellule n'a pas plus d'observations que de VD ;
#   "singulier" la covariance d'une cellule n'est pas inversible ;
#   "fragile"   calcul possible, approximation jugée peu fiable ;
#   "ok"        résultat interprétable.
covarianceSinguliere <- function(y){
  r <- sweep(y,2,colMeans(y))
  e <- sqrt(colSums(r^2)/(nrow(y)-1))
  fixe <- e<=1e-9*pmax(apply(abs(y),2,max),1e-300)
  if(any(fixe)) return(paste("VD constante :",paste(colnames(y)[fixe],collapse=", ")))
  if(qr(sweep(r,2,e,"/"),tol=1e-7)$rank<ncol(y)) return("VD exactement redondantes")
  NA_character_
}
box_m_test <- function(Y,groupe,etiquettes=NULL){
  groupe <- factor(groupe)
  ns <- as.numeric(table(groupe)); k <- length(ns); p <- ncol(Y); N <- nrow(Y)
  if(is.null(etiquettes)) etiquettes <- levels(groupe)
  if(k<2||min(ns)<=p) return(list(statut="effectif",fiable=FALSE,cellules=etiquettes[ns<=p]))
  if(is.null(colnames(Y))) colnames(Y) <- paste0("Y",seq_len(p))
  motifs <- vapply(split.data.frame(Y,groupe),covarianceSinguliere,character(1))
  if(any(!is.na(motifs))) return(list(statut="singulier",fiable=FALSE,
    cellules=paste0(etiquettes[!is.na(motifs)]," (",motifs[!is.na(motifs)],")")))
  tryCatch({
    logdet <- function(S){
      d <- determinant(S,logarithm=TRUE)
      if(d$sign<=0||!is.finite(d$modulus)) stop("Matrice non définie positive.")
      as.numeric(d$modulus)
    }
    S <- lapply(split.data.frame(Y,groupe),cov)
    v <- ns-1
    commune <- Reduce("+",Map("*",S,v))/(N-k)
    M <- (N-k)*logdet(commune)-sum(v*vapply(S,logdet,numeric(1)))
    c1 <- (sum(1/v)-1/(N-k))*(2*p^2+3*p-1)/(6*(p+1)*(k-1))
    c2 <- (sum(1/v^2)-1/(N-k)^2)*(p-1)*(p+2)/(6*(k-1))
    f1 <- p*(p+1)*(k-1)/2
    f2 <- (f1+2)/abs(c2-c1^2)
    Fv <- if(c2>c1^2) M*(1-c1-f1/f2)/f1 else {
      b <- f2/(1-c1+2/f2)
      if(M>=b) Inf else f2*M/(f1*(b-M))
    }
    list(statut=if(c1<=.25)"ok" else "fragile",M=M,F=Fv,df1=f1,df2=f2,p.value=pf(Fv,f1,f2,lower.tail=FALSE),c1=c1,fiable=c1<=.25)
  },error=function(e) list(statut="singulier",fiable=FALSE,cellules="cellule non identifiée"))
}

# ---- Analyse complète -----------------------------------------------------
analyser <- function(obj,type="III"){
  g <- droplevels(as.data.frame(obj$g))
  Y <- obj$Y
  stopif(!ncol(g)%in%2:3 || !ncol(Y)%in%2:6,"Sélectionnez 2 ou 3 facteurs et de 2 à 6 VD.")
  stopif(anyNA(g)||!all(is.finite(Y)),"Des valeurs manquent ou sont non finies.")
  noms <- if(is.null(obj$noms)) names(g) else unname(obj$noms)
  names(g) <- LETTERS[seq_len(ncol(g))]
  noms <- setNames(noms,names(g))
  niveaux <- vapply(g,nlevels,integer(1))
  mauvais <- !niveaux%in%2:4
  stopif(any(mauvais),paste0("Chaque facteur doit avoir de 2 à 4 modalités. À revoir : ",
    paste0(noms[mauvais]," (",niveaux[mauvais],")",collapse=", "),"."))
  grille <- expand.grid(lapply(g,levels),stringsAsFactors=TRUE)
  id <- 1L+as.integer(as.matrix(as.data.frame(lapply(g,as.integer)))%*%cumprod(c(1L,head(niveaux,-1L))))-
        sum(cumprod(c(1L,head(niveaux,-1L))))
  n <- tabulate(id,nrow(grille))
  etiquettes <- do.call(paste,c(lapply(grille,as.character),sep=" · "))
  enumerer <- function(i) paste0(paste(head(etiquettes[i],4),collapse=" ; "),if(sum(i)>4)" ; …")
  stopif(any(n==0),paste0("Combinaison sans observation : ",enumerer(n==0),". Toutes les combinaisons de modalités doivent être observées."))
  stopif(any(n<2),paste0("Chaque cellule doit contenir au moins deux observations. À revoir : ",enumerer(n<2),"."))
  p <- ncol(Y); N <- nrow(Y); df <- N-nrow(grille)
  stopif(df<=p,"Il y a trop peu d’observations pour ce nombre de cellules et de VD.")
  M <- rowsum(Y,id)/n
  dimnames(M) <- list(NULL,colnames(Y))
  R <- Y-M[id,,drop=FALSE]
  dimnames(R) <- list(NULL,colnames(Y))
  E <- crossprod(R)
  fixe <- sqrt(diag(E)/df) <= 1e-10*pmax(apply(abs(Y),2,max),1e-300)
  stopif(any(fixe),paste0("Aucune variation à l’intérieur des cellules pour ",paste(colnames(Y)[fixe],collapse=", "),"."))
  stopif(qr(scale(R,center=FALSE))$rank<p,"Des VD sont redondantes. L’une d’elles se calcule exactement à partir des autres.")
  proj <- projections(grille,niveaux,n,type)
  # Contribution de chaque effet telle que son test la définit.
  termes <- setNames(lapply(names(proj),function(k)
    contributions(grille,niveaux,if(type=="II") modeleReduit(grille,niveaux,n,k)%*%M else M)[[k]]),names(proj))
  W <- solve(chol(E/df))
  axes <- lapply(names(proj),function(k){
    H <- hypothese(proj[[k]],M,n)
    q <- ncol(proj[[k]])
    ev <- eigen(crossprod(W,H%*%W)/df,symmetric=TRUE)
    garde <- seq_len(min(p,q))
    a <- W%*%ev$vectors[,garde,drop=FALSE]
    dimnames(a) <- list(colnames(Y),paste0("D",garde))
    Fv <- diag(H)/q/(diag(E)/df)
    pv <- pf(Fv,q,df,lower.tail=FALSE)
    list(H=H,q=q,a=a,structure=cor(R,R%*%a),lambda=pmax(ev$values[garde],0),
      uni=data.frame(VD=colnames(Y),F_obs=Fv,p=pv,Holm=p.adjust(pv,"holm"),
                     eta2_partiel=diag(H)/diag(H+E),row.names=NULL),
      scores=(termes[[k]][id,,drop=FALSE]+R)%*%a)
  })
  names(axes) <- names(proj)
  tab <- do.call(rbind,lapply(names(axes),function(k)
    cbind(Effet=k,criteres(axes[[k]]$lambda,p,axes[[k]]$q,df))))
  tab <- tab[order(match(tab$Test,c("Pillai","Wilks","Hotelling-Lawley","Roy"))),]
  rownames(tab) <- NULL
  obj[c("g","Y","noms","tab","axes","cells","id","n","M","R","E","df","type","proj","niveaux")] <-
    list(g,Y,noms,tab,axes,grille,id,n,M,R,E,df,type,proj,niveaux)
  obj$cell <- factor(etiquettes[id],levels=etiquettes)
  obj$equilibre <- length(unique(n))==1
  obj$box <- box_m_test(Y,id,etiquettes)
  if(!is.null(obj$mu)) obj$muCell <- rowsum(obj$mu,id)/n
  obj
}
# Pillai selon les trois types de sommes de carrés, pour le même modèle.
comparerTypes <- function(o){
  z <- lapply(c("I","II","III"),function(type){
    proj <- projections(o$cells,o$niveaux,o$n,type)
    vapply(proj,function(q)pillai(hypothese(q,o$M,o$n),o$E,ncol(q),o$df)[["p"]],numeric(1))
  })
  data.frame(Effet=lib(names(o$axes),o$noms),p_I=z[[1]],p_II=z[[2]],p_III=z[[3]],row.names=NULL)
}
# Moyennes marginales. M : cellules à poids égaux. brut : moyenne de toutes les
# observations. h : somme des poids au carré divisés par n (erreur type).
marges <- function(o,fac,M=o$M){
  cl <- o$cells[fac]
  cle <- function(z) do.call(paste,c(lapply(z,as.integer),sep="_"))
  u <- unique(cl)
  i <- match(cle(cl),cle(u))
  K <- nrow(cl)/nrow(u)
  n <- as.integer(rowsum(o$n,i)[,1])
  rownames(u) <- NULL
  list(g=u,M=rowsum(M,i)/K,brut=rowsum(M*o$n,i)/n,n=n,h=rowsum(1/o$n,i)[,1]/K^2)
}
# Moyennes que compare réellement le test de l'effet k. Type III : poids égaux.
# Type II : moyennes ajustées du modèle sans les interactions contenant k.
moyennesEffet <- function(o,k,type=o$type){
  fac <- facteurs(k)
  m <- marges(o,fac)
  m$ajustees <- type=="II"&&!o$equilibre&&length(fac)<length(o$niveaux)
  if(m$ajustees){
    cle <- function(z) do.call(paste,c(lapply(z,as.integer),sep="_"))
    i <- match(cle(o$cells[fac]),cle(m$g))
    K <- rowsum(modeleReduit(o$cells,o$niveaux,o$n,k),i)*nrow(m$g)/nrow(o$cells)
    m$M <- K%*%o$M
    m$h <- drop(K^2%*%(1/o$n))
  }
  m
}
# Comparaisons de deux modalités du facteur focal dans chaque contexte.
simples <- function(o,focal){
  autres <- setdiff(names(o$cells),focal)
  ctx <- interaction(o$cells[autres],sep=" · ")
  p <- ncol(o$Y)
  df2 <- o$df-p+1
  inv <- solve(o$E/o$df)
  out <- list()
  for(j in levels(ctx)) for(v in combn(levels(o$cells[[focal]]),2,simplify=FALSE)){
    i <- vapply(v,function(u) which(ctx==j & o$cells[[focal]]==u),integer(1))
    d <- o$M[i[2],]-o$M[i[1],]
    T2 <- drop(crossprod(d,inv%*%d))/sum(1/o$n[i])
    Fv <- T2*df2/(p*o$df)
    out[[length(out)+1]] <- data.frame(Contexte=j,Contraste=paste(v[2],"−",v[1]),
      T2=T2,F_obs=Fv,ddl1=p,ddl2=df2,p=pf(Fv,p,df2,lower.tail=FALSE))
  }
  res <- do.call(rbind,out)
  res$Holm <- p.adjust(res$p,"holm")
  res
}
# Décisions de Pillai sur B nouveaux échantillons. Le plan ne changeant pas,
# les projections ne sont calculées qu'une fois.
rejets <- function(pars,B,type="III",avancer=function(x)NULL){
  pop <- do.call(population,pars[setdiff(names(pars),"graine")])
  a <- analyser(list(g=pop$g,Y=tirer(pop,pars$graine+1),mu=pop$mu),type)
  w <- sqrt(a$n)
  sortie <- t(vapply(seq_len(B),function(i){
    Y <- tirer(pop,pars$graine+i)
    M <- rowsum(Y,a$id)/a$n
    E <- crossprod(Y)-crossprod(M*w)
    if(i%%25==0||i==B) avancer(i/B)
    vapply(a$proj,function(q)pillai(hypothese(q,M,a$n),E,ncol(q),a$df)[["p"]]<.05,logical(1))
  },logical(length(a$proj))))
  list(sig=sortie,nul=effetsNuls(a))
}
# L'hypothèse testée est-elle vraie dans la population ? En type II, un effet
# d'amplitude nulle peut différer de zéro si une interaction est présente.
effetsNuls <- function(a) vapply(a$proj,function(q)sum(diag(hypothese(q,a$muCell,a$n)))<1e-9*sum(a$n),logical(1))

# ---- Démonstration : une MANOVA ou plusieurs ANOVA ? ----------------------
# Plan 2 x 2, 20 observations par cellule. Seul l'effet de A est étudié.
scenariosAnova <- c("Aucun effet"="nul","Effets opposés sur des VD très corrélées"="oppose","Effet sur une seule VD, sans corrélation"="une")
demoAnova <- function(scenario,p,B=1000,graine=1){
  rho <- c(nul=.3,oppose=.7,une=0)[[scenario]]
  pop <- population(c(2,2),20,p,rho,c(A=0))
  poids <- switch(scenario,nul=rep(0,p),oppose=.14*(-1)^(0:(p-1)),une=c(.36,rep(0,p-1)))
  pop$mu <- outer(ifelse(pop$g$A=="A2",1,-1),poids)
  id <- as.integer(interaction(pop$g)); n <- tabulate(id); q <- outer(c(-1,1,-1,1),1)/2; df <- sum(n)-4
  r <- t(vapply(seq_len(B),function(i){
    Y <- tirer(pop,graine+i); M <- rowsum(Y,id)/n
    E <- crossprod(Y)-crossprod(M*sqrt(n)); H <- hypothese(q,M,n)
    u <- pf(diag(H)/(diag(E)/df),1,df,lower.tail=FALSE)
    c(any(u<.05),min(u)<.05/p,pillai(H,E,1,df)[["p"]]<.05)
  },logical(3)))
  s <- colSums(r)
  ci <- vapply(s,function(x)as.numeric(binom.test(x,B)$conf.int),numeric(2))
  data.frame(Méthode=c("ANOVA séparées, sans correction","ANOVA séparées, avec Holm","MANOVA (Pillai)"),taux=s/B,inf=ci[1,],sup=ci[2,])
}
