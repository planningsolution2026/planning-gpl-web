d <- read.csv('data/indicadores.csv', fileEncoding='UTF-8', stringsAsFactors=FALSE)
barras <- function(grupo,titulo) {
 z <- d[d$grupo==grupo,]; z <- z[order(z$valor),]
 op <- par(mar=c(2,13,3,2),bg='white',col.axis='#243b50',family='sans'); on.exit(par(op))
 x <- barplot(z$valor,names.arg=z$indicador,horiz=TRUE,las=1,col=rep(c('#087f83','#14657a'),length.out=nrow(z)),border=NA,xlim=c(0,max(z$valor)*1.28),cex.names=.9,axes=FALSE)
 text(z$valor,x,labels=paste0(z$valor,'  |  ',round(z$valor/sum(z$valor)*100,1),'%'),pos=4,col='#10263d',font=2,cex=.85)
 title(main=titulo,col.main='#10263d',cex.main=1.15)
}
mensual <- function(){
 z <- c(11,34,10,11,69,57,4,9,5,7); op <- par(mar=c(3,4,3,1),bg='white');on.exit(par(op))
 x <- barplot(z,names.arg=c('Mar','Abr','May','Jun','Jul','Ago','Sep','Oct','Nov','Dic'),col=ifelse(z>=50,'#087f83','#a6cbd0'),border=NA,ylim=c(0,80),las=1,ylab='Registros',main='Publicaciones por mes | 2026')
 text(x,z+3,z,font=2,col='#10263d')
}
tiempos <- function(){z<-read.csv('data/tiempos.csv');op<-par(mar=c(3,12,3,2),bg='white');on.exit(par(op));x<-barplot(z$max,names.arg=z$categoria,horiz=TRUE,las=1,col=c('#a6cbd0','#087f83'),border=NA,xlim=c(0,1800),main='Escenario superior de esfuerzo | horas-persona',axes=FALSE);text(z$max,x,paste0(z$max,' h'),pos=4,font=2,col='#10263d')}