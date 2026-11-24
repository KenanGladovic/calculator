# Kommentarer
# (brug "#" ofte for at tilføje kommentarer

#######################################################
# 1. Standardfunktioner

exp(1)

log(1)  # naturlige logaritme

cos(0)

abs(-3)  # absolutværdi

sqrt(9)  # kvadratrod

######################################################
# 2. definer variabler 

x=5

y = 3    # bedre layout - ingen effekt på beregning

x+y

#######################################################
# 3. vektorer

x = c(2,0,-1,5)    # c= 'combine'

y = 5:14          # colon: hvis man vil have alle heltal fra 5 til 14           

2*x               #funktioner anvendes på alle indgange i en vektor

x/2

x+1               # også her

exp(x)            # eller her

max(x)            # dog (naturligvis) ikke med min() og max()

x[2]              # anden indgang

x[2:3]            # indgang med index 2 og 3

x[c(1,4)]         # indgange med index 1 og 4    

################################################################
# 4. regne med vektorer

x+y               # summe indgangsvis, men forkert: ikke samme størrelse

y=5:8

x+y              # summe indgangsvis (nu virker det)

sum(x)           # læg alle indgange sammen

cumsum(x)        # cumulativ sum

mean(x)          # gennemsnit over alle indgange (se tavle)

var(x)           # 'empiriske varians' (se tavle)

##################################################################
# 5. grapher

y = c(-1,3,2,0,6,-2)     # nogle tal

plot(y)          # plot indgange (med index på x-aksen)

x = -10:10       # plot linje i tre trin
y =  3*x+5
plot(x,y)

# Hvordan fås en linje med flere punkter (igen for x i [-10,10])? 
x = (-100:100)/10       # plot linje i tre trin
y =  3*x+5
plot(x,y)

# Hvordan tegner jeg funktionen 15*sin(x)? 
x = (-100:100)/10       # plot linje i tre trin
y =  15*sin(x)
plot(x,y)

# Hvordan tegner jeg begge funktioner i et plot? 
                         # points()

x = (-100:100)/10     
y =  3*x+5
plot(x,y)

x = (-100:100)/10     
y =  15*sin(x)
points(x,y)


##############################################################
# 6. Udfald af stokastiske variabler

sample(1:6,1)   # slå en terning én gang

# Hvordan slår vi terningen 10 gange? cf. hjælp
sample(1:6,10,replace=TRUE)   # slå en terning én gang


# Standardfordelinger pois(), binom(), geom(), nbinom() med `r` foran (random!)


rnbinom(1,10,0.9)  # 1 Pascal-fordelt variable, m=10, p=0.7 
#Had er galt?

rnbinom(1,10,0.9)+10  

##############################################################
# 7. Sandhedsvariabler

5 < 4

5 >= 4

5 == 4   # "=" fungerer ikke her

5 != 4   # `ikke lige med'

TRUE & FALSE   # og 

TRUE | FALSE   # eller 

# Eksempel 
x=c(3,5,-4,-6,11,12,-3)  

# Find alle indices (positioner) af positive tal i x 
x>0

# Find alle positive tal i x 
x[x>0]

# Find alle positive tal strengt mindre end 10 i x 
x[(x>0)&(x<10)]

# Man kan regne: TRUE=1 og FALSE=0 
5*(x<0)

################################################################
# Simulationseksempel Øvelse 5 (uge 4, Kap. 3.3) 
N = 1000000
X = rbinom(N,50,0.5)
Y = X>30
mean(Y)

################################################################
# LLN for Geometric(1/2)

N = 10^3
X = rgeom(N,1/2)+1  # Simuler N stok. variable med geometric(1/2) fordeling
                  # Husk at R parametriserer anderledes: derfor `+1'  
Y = cumsum(X)           # kumulativ sum
k = c(1:N)          # vektor med stigende tal 
Z = Y/k                 # vektor med gennemsnit
plot(Z)

# Hvis man vil, kan man tilføje linjen, hvor det konvergerer hen ifølge LLN
# lines(c(x1,x2),c(y1,y2)) tegner en linje fra (x1,y1) til (x2,y2)
lines(c(0,N),c(2,2),col='red')























