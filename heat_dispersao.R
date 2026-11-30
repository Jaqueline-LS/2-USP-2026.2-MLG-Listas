library(viridis)

plot.heat_dispersao<-function(x,y){
  
  # densidade de cada ponto (kernel 2D)
  bw <- function(v) {
    b <- MASS::bandwidth.nrd(v)
    if (b <= 0) b <- 1.06 * sd(v) * length(v)^(-1/5)
    if (b <= 0) b <- 0.5
    b
  }
  
  dens <- MASS::kde2d(x, y, h = c(bw(x), bw(y)), n = 100)
  
  
  
  ix <- findInterval(x, dens$x)
  iy <- findInterval(y,  dens$y)
  dens <- dens$z[cbind(ix, iy)]
  
  # ordena para os pontos mais densos ficarem por cima
  o <- order(dens)
  
  cores <- inferno(100, direction = -1, begin = 0, end=0.8)[cut(dens[o], 100)]
  
  plot(x[o], y[o], col = cores, pch = 16, cex = 1.2,
       xlab = deparse(substitute(x)), ylab = deparse(substitute(y)),
       main = "")
  lines(smooth.spline(x, y, df = 4, tol=1E-6), lwd = 2, col = "black")
}
