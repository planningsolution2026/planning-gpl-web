d <- read.csv('data/indicadores.csv', fileEncoding='UTF-8', stringsAsFactors=FALSE)
barras <- function(grupo, titulo) {
  z <- d[d$grupo==grupo,]; z <- z[order(z$valor),]
  op <- par(mar=c(3, 12, 2, 2), bg='#f4f7f8', col.axis='#243b50'); on.exit(par(op))
  x <- barplot(z$valor, names.arg=z$indicador, horiz=TRUE, las=1, col='#087f83', border=NA, xlim=c(0,max(z$valor)*1.22), cex.names=.82, axes=FALSE)
  text(z$valor, x, labels=z$valor, pos=4, col='#10263d', font=2)
  title(main=titulo, col.main='#10263d', cex.main=1)
}
