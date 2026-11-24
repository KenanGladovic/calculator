##############
# God model 

x=-20:20
Y=3-2*x
plot(x,Y)
cor(x,Y)^2
# r^2=1 perfect fit

###############
# Dårlig model 

x=-20:20
Y=runif(41,-40,40)
plot(x,Y)
cor(x,Y)^2
# r^2 ca 0, linear model skal ikke bruges her 



###############
# ok model 

x=-20:20
Y=rnorm(41,x,5)
plot(x,Y)
cor(x,Y)^2
# r^2 ca 0.8, linear model ok her 


###############
# D?rlig model 

x=-20:20
Y=20-x^2
plot(x,Y)
cor(x,Y)^2
# r^2 ca 0, d?rlig: data har struktur, men ikke line?rt



