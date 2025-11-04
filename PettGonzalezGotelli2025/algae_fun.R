###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: algae_fun.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Functions to calculate algal biovolume
###############################################################################

cylinder<-function(d, h){
  (pi/4) * (d^2) * h
}
sphere<-function(d){
  (pi/6)*(d^3)
}
ellipsoid<-function(d, h){
  (pi/6) * (d/1.25) * d * h
}
prolateSpheroid<-function(d, h){
  (pi/6) * (d^2) * h
}
halfellipsoid<-function(d, h){
  ((pi/6) * (d^2) * h)/2
}
sickleShapedPrism<-function(d, h, w){
  c<-0.538
  (pi/4) * c * (w * d - w * (d-h))
}
cube<-function(d, h, w){
  d*h*w
}
cone2<-function(d, h){
  (pi/12) * (d^2) * h
}
halfEllipsoid2<-function(d, h, w){
  (pi/6) * (d^2) * h
}
ellipticprism<-function(d, h, w){
  (pi/4)*d*h*w
}
coneHalfSphere<-function(d, h){
  (pi/12)*(d^2)*(h+(d/2))
}
TruncCone<-function(d, h){
  (1/3) * pi * 0.538 * (((h^2)+h) * ((d^2)+d))
}



