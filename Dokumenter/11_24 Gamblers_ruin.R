#  Gambler's ruin 


N=100
i=0:100
p=0.6       #forskellig fra 1/2
q=(1-p)/p
a=(1-q^i)/(1-q^N)       #absobrtions-ss når A starter med i $

plot(i,a)
a[1:10]


#spillet er fair når A's startkapital er 
log((1+q^N)/2)/log(q)

