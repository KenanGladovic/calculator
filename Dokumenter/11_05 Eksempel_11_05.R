#  Eksempel 11.5
P=matrix(c(1/2,1/2,1/3,2/3),nrow=2,byrow=TRUE)
P

# beregn pi^(0) gange P^10, hvor vi antager X_0=1
c(1,0) %*% P%^%2

#ooops, rækkefølgen ..
c(1,0) %*% (P%^%2)

# kommet i balance for store n ... 
c(1,0) %*% (P%^%10)

# hvad hvis vi starter i 2? 
c(0,1) %*% (P%^%10)



