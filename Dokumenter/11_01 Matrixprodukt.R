#  Matrixprodukt

A = matrix(c(2,3,4,1),nrow=2,byrow=TRUE)
A
# indgang i=1,j=2
A[1,2]
# første række 
A[1,]
# anden søjle 
A[,2]
# vi ser at R skiller ikke mellem 
# rækkevektorer og søjlevektorer

# en anden matrix
B = matrix(c(1,3,2,0),nrow=2,byrow=TRUE)
B

# matrixprodukt
A %*% B

# matrixprodukt er ikke almindelig R-produkt
A * B

# matrixprodukt er ikke kommutativ (må ikke bytte rundt)
B %*% A



# Hvordan beregner jeg potenser? 
A^2
# Nej!!!!POF! Indgangsvis

# Korrekt er A %^% 2 efter vi har aktiveret "expm"
# dvs. 
#
# 1) installer package expm (skal kun gøres én gang for alle)
# Dette gøres i RStudios vindue i det højre nederste hjørne, 
# klikke på fanen "Packages" og derefter på fanen "Install". 
# I vinduet der popper op taster man "expm" og trykker "install".
#
# 2) aktiver med flueben i Rstudio 
# (skal gøres hver gang vi starter en ny session)
# Dette gøres i RStudios vindue igen i det højre nederste hjørne, 
# ved at klikke på fanen "Packages" og så scrolle ned i listen 
# af packages indtil man har fundet "expm" hvor man 
# sætter et flueben foran. 
A %^% 2


# Hvad med lineære systemer? 
b = c(7,9)
# Løs systemet A *(søjle x,y)=b 
solve(A,b)

# gør prøve 
z = solve(A,b)
A %*% z

# Igen: rækkefølge vigtig! 
# (R tager z som søjle eller række, 
# alt efter hvad der passer)
z %*% A
b

P <- matrix(c(0.94, 0.06,
              0.12, 0.88), nrow = 2, byrow = TRUE)

pi0 <- c(0.36, 0.64)
pi0 %*% (P %^% 2)   # pi2 (2028)
pi0 %*% (P %^% 3)   # pi3 (2038)

