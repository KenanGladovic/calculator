#  Eksempel 11.15


# angiv matrix A og b
A=matrix(c(1/4-1,1/3,1/2,1/2,-1,0,1,1,1),nrow=3,byrow=TRUE)
A
b=c(0,0,1)

# find pi
pi=solve(A,b)
pi

# gør prøve
P=matrix(c(1/4,1/2,1/4,1/3,0,2/3,1/2,0,1/2),nrow=3,byrow=TRUE)
P
pi %*% P
pi

# mean return times
1/pi
