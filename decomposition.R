# Une ligne de poids par cellule. Le dénominateur d'erreur est celui du modèle complet.
decomposer <- function(a,ordre,paires,etape,fixes){
  g <- a$g[ordre]
  stopifnot(setequal(ordre,names(a$g)), length(ordre)==ncol(a$g))
  cells <- a$cells[ordre]
  n <- a$n
  means <- a$M
  key <- strsplit(etape,"/",fixed=TRUE)[[1]]
  vary <- as.integer(strsplit(key[1],"")[[1]])
  fixed <- if(length(key)>1) as.integer(strsplit(key[2],"")[[1]]) else integer()
  inside <- rep(TRUE,nrow(cells))
  for(i in fixed) inside <- inside & cells[[i]]==fixes[[i]]
  av <- setdiff(seq_along(g),c(vary,fixed))
  div <- prod(sapply(g,nlevels)[av])
  w <- as.numeric(inside)/div
  L <- matrix(w,ncol=1)
  for(i in vary){
    j <- as.integer(cells[[i]])
    v <- paires[[i]]
    stopifnot(length(unique(v))==2,all(v%in%seq_len(nlevels(g[[i]]))))
    w <- w*((j==v[2])-(j==v[1]))
    h <- contr.helmert(nlevels(g[[i]]))[j,,drop=FALSE]
    L <- do.call(cbind,lapply(seq_len(ncol(h)),function(k)L*h[,k]))
  }
  # Moyennes à poids égaux (hypothèse de type III), y compris lorsque plus de deux modalités sont présentes.
  D <- crossprod(L,means)
  H <- crossprod(D,solve(crossprod(L,L/n),D))
  V <- sum(diag(solve(a$E+H,H)))
  p <- ncol(a$Y)
  q <- ncol(L)
  s <- min(p,q)
  df1 <- s*max(p,q)
  df2 <- s*(a$df-p+s)
  Fv <- df2/df1*V/(s-V)
  omnibus <- data.frame(Pillai=V,F_approx=Fv,ddl1=df1,ddl2=df2,p=pf(Fv,df1,df2,lower.tail=FALSE))
  delta <- drop(crossprod(w,means))
  var <- a$E/a$df*sum(w^2/n)
  t2 <- drop(crossprod(delta,solve(var,delta)))
  df <- a$df-p+1
  f <- t2*df/(p*a$df)
  contrast <- data.frame(T2=t2,F_obs=f,ddl1=p,ddl2=df,p=pf(f,p,df,lower.tail=FALSE))
  margin <- qt(.975,a$df)*sqrt(diag(var))
  detail <- data.frame(VD=colnames(a$Y),Estimation=delta,Borne_inf=delta-margin,Borne_sup=delta+margin,row.names=NULL)
  list(cells=cells,w=w,means=means,omnibus=omnibus,contrast=contrast,detail=detail,
       vary=vary,fixed=fixed,av=av,ordre=ordre,paires=paires,fixes=fixes,n=n)
}
titreD <- function(d,noms=NULL){
  x <- paste(nomme(d$ordre[d$vary],noms),collapse=" × ")
  if(length(d$fixed))x <- paste(x,"pour",paste(mapply(modalite,d$ordre[d$fixed],unlist(d$fixes[d$fixed]),MoreArgs=list(noms=noms)),collapse=", "))
  if(length(d$av))x <- paste(x,"en moyennant sur",paste(nomme(d$ordre[d$av],noms),collapse=" et "))
  x
}
calculD <- function(d,j,noms=NULL){
  # Réductions successives de la première différence à la différence triple.
  v <- d$vary
  u <- d$w!=0
  z <- d$cells[u,v,drop=FALSE]
  y <- d$means[u,j]
  label <- function(i,k) levels(z[[i]])[d$paires[[v[i]]][k]]
  etages <- list()
  for(i in seq_along(v)){
    ctx <- if(i<length(v))interaction(z[(i+1):length(v)],drop=TRUE,sep=" · ") else factor(rep("Ensemble",nrow(z)))
    parts <- split(seq_len(nrow(z)),ctx)
    vals <- lapply(parts,function(idx){
      val <- function(k)mean(y[idx[z[[i]][idx]==label(i,k)]])
      a <- val(1); b <- val(2)
      data.frame(Étape=i,Contexte=if(i<length(v))paste(vapply(names(z)[(i+1):length(v)],function(f)modalite(f,as.character(z[[f]][idx[1]]),noms),character(1)),collapse=" · ") else "Final",
       Différence=paste(label(i,2),"−",label(i,1)),
       Calcul=if(a<0)paste0(ch(b)," − (",ch(a),")") else paste(ch(b),"−",ch(a)),Résultat=b-a)
    })
    etages[[i]] <- do.call(rbind,vals)
    y <- etages[[i]]$Résultat
    z <- z[vapply(parts,function(idx)idx[1],integer(1)),,drop=FALSE]
  }
  do.call(rbind,etages)
}
