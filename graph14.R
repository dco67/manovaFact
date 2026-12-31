dessiner14 <- function(d,layers){
 z <- d$z
 v <- z[z$visible,,drop=FALSE]
 pal <- setNames(couleurs[seq_along(levels(z$Groupe))],levels(z$Groupe))
 g <- ggplot(v,aes(X,Y,colour=Groupe))+
   geom_hline(yintercept=d$centre[2],colour="#9fb0be",linetype=3)+
   geom_vline(xintercept=d$centre[1],colour="#9fb0be",linetype=3)+
   scale_colour_manual(values=pal,drop=FALSE)+labs(x=d$vars[1],y=d$vars[2],colour=d$nomA)+theme_app()
 if("points"%in%layers && !is.null(d$points))
   g <- g+geom_point(data=d$points,alpha=.2,size=1.5)
 if("ellipse"%in%layers && !is.null(d$ellipse)){
   pol <- do.call(rbind,lapply(seq_len(nrow(v)),function(i){
    e <- d$ellipse*d$rayon[v$Cellule[i]]
    data.frame(X=v$X[i]+e[,1],Y=v$Y[i]+e[,2],Groupe=v$Groupe[i],id=i)
   }))
   g <- g+geom_path(data=pol,aes(group=id),linewidth=.7,alpha=.75)
 }
 if("axes"%in%layers && ncol(d$axes)>0){
   for(i in seq_len(ncol(d$axes))){
     u <- d$axes[,i]
     if(abs(u[1])<1e-8)g <- g+geom_vline(xintercept=d$centre[1],linetype=i+1)
     else g <- g+geom_abline(slope=u[2]/u[1],intercept=d$centre[2]-d$centre[1]*u[2]/u[1],linetype=i+1)
   }
 }
 if("vect"%in%layers&&d$actif){
   arrows <- v[abs(v$DX)+abs(v$DY)>1e-10,,drop=FALSE]
   if(nrow(arrows))g <- g+geom_point(data=arrows,aes(X-DX,Y-DY),shape=1,size=3)+
    geom_segment(data=arrows,aes(x=X-DX,y=Y-DY,xend=X,yend=Y),arrow=grid::arrow(length=grid::unit(3,"mm"),type="closed"),linewidth=.85)
 }
 g <- g+geom_point(size=4.2,shape=18)
 if("lab"%in%layers)g <- g+geom_text(aes(label=Cellule),vjust=-.85,check_overlap=TRUE,size=5,show.legend=FALSE)
 # Échelle constante quand on masque des termes.
 g+expand_limits(x=range(d$bornes[,1]),y=range(d$bornes[,2]))+
   scale_x_continuous(expand=expansion(mult=.1),labels=virgule)+scale_y_continuous(expand=expansion(mult=.13),labels=virgule)+
   coord_fixed(ratio=d$ratio)
}
