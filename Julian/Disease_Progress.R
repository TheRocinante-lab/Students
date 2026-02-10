#Input
  # x -> a vector of absolute days after a reference
    # i.e. if you measure the disease 4 times each 5 days after anthesis x vector should be c(5,10,15,20)
  # y -> a vector of measures in the same scale, i.e., c(40,60,80,90)
  # add0 -> adds a origin point (day 0 and disease 0). Recommended only if you have only one true measure.
  # ymax -> for relative measurements, the potential maximum disease is required. If you evaluate a percentage,
    # the maximum will be 100%. If you use a scale 1-9, 9 will be that maximum.
  
 #Output
  # AUDPC and AUDPS families of functions returns area in square units or relative square units.
  # Angle measures are given in degrees.


AUDPC = function(x,y,add0 = T){
  if (add0){
    x = c(0,x)
    y = c(0,y)
  }
  output = 0
  n = length(x)
  for (i in c(1:(n-1))){
    output = output + (y[i]+y[i+1])*(x[i+1]-x[i])/2
  }
  return (output)
}

AUDPS = function(x,y,add0 = F){
  if (add0){
    x = c(0,x)
    y = c(0,y)
  }
  n = length(x)
  D = x[n] - x[1]
  output = AUDPC(x,y,add0) + ((y[1]+y[n])/2)*D/(n-1)
  return (output)
}

sAUDPC = function(x,y,add0=T){
  n = length(x)
  if (add0){
    D = x[n]
  }
  else{
    D = x[n] - x[1]
  }
  output = AUDPC(x,y,add0)/D
  return (output)
}

sAUDPS = function(x,y,add0=F){
  n = length(x)
  if (add0){
    n = n+1
  }
  D = x[n] - x[1]
  output = AUDPS(x,y,add0)*((n-1)/(D*n))
  return (output)
}

rAUDPC = function(x,y,ymax=100){
  output = sAUDPC(x,y)/ymax
  return (output)
}

rAUDPS = function(x,y,ymax=100){
  output = sAUDPS(x,y)/ymax
  return (output)
}

last.point.angle = function(x,y){
  output = atan(y/x)*180/pi
  return (output)
}

mid.point.angle = function(x,y){
  n = length(x)
  j = n
  for (i in c(n:2)){
    if (y[i-1] >= y[i]){
      j = i-1
    }
    else{
      break
    }
  }
  midx = (x[j]+x[n])/2
  output = atan(y[j]/midx)*180/pi
  return (output)
}
