auto=read.table("C:/Users/giova/Giogiò/Universita/Campionamento/auto-mpg.data",header=F,
                col.names=c("mpg","cylinders","displacement","horsepower","weight","acceleration"
                            ,"model year","origin","car names"))

#Visualizzazione struttura dataset
str(auto)

#Conversione variabile horsepower in numeric
auto$horsepower=as.numeric(auto$horsepower)

#Conversione variabili in unità di misura europee
auto$mpg=(auto$mpg*0.43)
auto$weight=auto$weight*0.453592
auto$displacement=auto$displacement*0.0163871*1000

#Cambiamo il nome alla variabile mpg (miglia per gallone) in km_l
colnames(auto)[c(1)]=c("km_l")

#Variabile di interesse: displacement
#variabili di stratificazione: cylinders, origin, km_l(consumo)
#Parametro di interesse: media


#ANALISI DESCRITTIVA 

#Visualizzazione auto divise per origine
tab_origin=table(auto$origin)
freq_origin=prop.table(tab_origin)
cbind(tab_origin,round(freq_origin*100,2))

#Visualizzazione auto divise per model year
tab_year=table(auto$model.year)
freq_year=prop.table(tab_year)
cbind(tab_year,round(freq_year*100,2))

#Visualizzazione auto divise per cilindri 
tab_cylinders=table(auto$cylinders)
freq_cylinders=prop.table(tab_cylinders)
cbind(tab_cylinders,round(freq_cylinders*100,2))

#Dataset uguale ad auto meno le variabili: cylinders, model.year, origin, 
#car.names
auto2=(auto[,-2][,-7][,-7][,-6])

#numeri di Tukey per le variabili di auto2
for(i in 1:5){
  print(colnames(auto2[i]))
  print(summary(auto2[,i]))
}

#varianza delle variabili
for(i in 1:5){
  print(var(auto2[i],na.rm =TRUE))
}

#Boxplot delle variabili di auto2n
par(mfrow=c(2,3))
for(i in 1:5){
  boxplot(auto2[,i],main=colnames(auto2)[i])
}
par(mfrow=c(1,1))

#Dataset divisi per Origine
Origine1=subset(auto,origin=="1")
Origine2=subset(auto,origin=="2")
Origine3=subset(auto,origin=="3")
#Dataset per origine meno le variabili: cylinders, model.year, origin, car.names
O1=(Origine1[,-2][,-7][,-7][,-6])
O2=(Origine2[,-2][,-7][,-7][,-6])
O3=(Origine3[,-2][,-7][,-7][,-6])

#Boxplot per origine
par(mfrow=c(2,3),oma=c(0,0,2,0))
boxplot(auto$km_l~auto$origin,main="km/l",xlab="",ylab="",ylim=c(3,21))
boxplot(auto$displacement~auto$origin,main="displacement",xlab="",ylab="",ylim=c(1100,7500))
boxplot(auto$horsepower~auto$origin,main="horsepower",xlab="",ylab="",ylim=c(45,230))
boxplot(auto$weight~auto$origin,main="weight",xlab="",ylab="",ylim=c(730,2335))
boxplot(auto$acceleration~auto$origin,main="acceleration",xlab="",ylab="",ylim=c(8,25))
mtext("Boxplot variabili per Origine",outer=T,cex=1)
par(mfrow=c(1,1))

#Scatterplot per displacement evidenziando origine

col1<-c("red", "green", "blue")

par(mfrow=c(1,2))
#km_l, displacement 
plot(auto$km_l,auto$displacement,col = col1[auto$origin],pch=19,xlab="km/l",ylab="displacement")
legend(cex=0.8, "topright", c( paste("Origine 1"),paste("Origine 2"),paste("Origine 3")),
      col=col1,pch=c(19,19,19))

#Scatterplot per displacement evidenziando numero cilindri

col2<-c("orange","pink","yellow","brown","light blue")

#km_l, displacement 
plot(auto$km_l,auto$displacement,col = col2[as.factor(auto$cylinders)],pch=19,xlab="km/l",ylab="displacement")
legend(cex=0.8, "topright", c( paste("3 cilindri"),paste("4 cilindri"),paste("5 cilindri"),
       paste("6 cilindri"), paste("8 cilindri")), col=col2,pch=c(19,19,19,19,19))

par(mfrow=c(1,1))

#km_l, horsepower
plot(auto$km_l,auto$horsepower,col = col1[auto$origin],pch=19)
legend(cex=0.8, "topright", c( paste("1"),paste("2"),paste("3")),
       col=col1,pch=c(19,19,19))

#horsepower, displacement
plot(auto$horsepower,auto$displacement,col = col1[auto$origin],pch=19)
legend(cex=0.8, "topleft", c( paste("1"),paste("2"),paste("3")),
       col=col1,pch=c(19,19,19))

#CAMPIONAMENTO CASUALE SEMPLICE

#N = numerosità dataset
#n = numerosità campionaria

#30 <= n <= 200
N=nrow(auto)
lista=c(1:N)
media=rep(0,171)
for (n in 30:200){
set.seed(532)
s = sample(lista,n)
s
media[n-29]=mean(auto$displacement[s])
}
media
x=c(30:200)

#Grafico taglia campionaria, stima del parametro
plot(x,media,xlim=c(30,210),xlab="taglia campionaria (n)",ylab="media campionaria",
     main="Grafico taglia-media campionaria",xaxt="n")
abline(h=mean(auto$displacement),col="red")
axis(1,at=seq(30,210,20))
legend(cex=0.8,"topright",c(paste("media reale")), col=c("red"),pch=c(19))

#Intervallo Confidenza per diversi n
limite_sinistro=c(1:171)
limite_destro=c(1:171)
media_displa=mean(auto$displacement)
std_displa=sd(auto$displacement)
alpha<-0.05
z_alpha<- -qnorm(alpha/2, 0, 1)
for(n in 30:200){
  limite_sinistro[n-29]=media[n-29]-((z_alpha*std_displa/sqrt(n))*
                                     sqrt((N-n)/(N-1)))
  limite_destro[n-29]=media[n-29]+((z_alpha*std_displa/sqrt(n))*
                                     sqrt((N-n)/(N-1)))
}

#Numero di IdC creati che contengono effettivamente il vero valore medio
contenuti=(limite_sinistro<media_displa & limite_destro>media_displa)
#cbind(limsin,limdes,s_n)
sum(contenuti)
#in percentuale
sum(contenuti/171)
#non lontano da 0.95 che ci aspettiamo

#Grafico ampiezze intervalli di confidenza
ampiezza_intervallo=c(1:171)
for(i in 1:171){
  ampiezza_intervallo[i]=limite_destro[i]-limite_sinistro[i]
}
plot(x,ampiezza_intervallo,xlab="taglia",xaxt="n")
axis(1,at=seq(30,210,20))

#Grafico IDC evidenziando in quali è contenuto il valore medio reale
xx<-cbind(x,x)
y<-cbind(limite_sinistro,limite_destro)
plot(x,ampiezza_intervallo,ylim=c((media_displa-400),(media_displa+1500)),xaxt="n",
     xlab="taglia campionaria (n)", ylab="IDC",main="Grafico intervalli di confidenza dei campioni")
for (i in 1:171)
{
  if (contenuti[i]==1)
    lines(xx[i,], y[i,], col="blue", lwd=3)
  else
    lines(xx[i,], y[i,], col="red", lwd=3)
}
abline(h=media_displa,col="green",lwd=2)
legend(cex=0.8,"topright",c(paste("non contiene media reale"),paste("contiene media reale"),
                            paste("media reale")), col=c("red","blue","green"),pch=c(19,19,19))
axis(1,at=seq(30,210,20))

#Scelta taglia campionaria
taglia=c(1:500)
for (d in 1:500){
  taglia[d]=N/(1+N*d^2/(z_alpha^2*std_displa^2))
}
taglia

par(mfrow=c(1,2))

plot(taglia,xlab="distanza media campionaria-media reale (d)",
     main="Andamento taglia campionaria al variare di d")

#Grafico varianza media campionaria al variare della taglia campionaria (Varianza CCS)
plot(x,{std_displa^2/x*(N-x)/(N-1)},xlab="taglia campionaria",xaxt="n",
     ylab="varianza media campionaria",main="Grafico varianza media campionaria al variare della taglia campionaria")
axis(1,at=seq(30,210,20))

par(mfrow=c(1,1))

#Scegliamo come taglia campionaria 95
n_campione=N/(1+N*300^2/(z_alpha^2*std_displa^2))
n_campione=95

#Dataset contenente il campione di taglia 95
for (n in 1:95){
  set.seed(532)
  s = sample(lista,n)
}
campione=auto[s,]

#STRATIFICAZIONE PER CYLINDERS

#Tabella numerosità per cylinders
table(auto$cylinders)
N_h_cilindri=matrix(c(208,87,103),nrow=1,ncol=3)
colnames(N_h_cilindri)=c("3-4","5-6","8")
rownames(N_h_cilindri)=c("N_h")
N_h_cilindri

#Tabella numero di unità da campionare in ogni strato
n_h_cilindri=n_campione*N_h_cilindri/N
rownames(n_h_cilindri)=c("n_h")
n_h_cilindri=round(n_h_cilindri,0)
n_h_cilindri
sum(n_h_cilindri)

#Essendo la somma 96, scegliamo di levare un elemento dallo strato più campionato
n_h_cilindri[1,1]=49
n_h_cilindri

#Dataset divisi per numero di cilindri
Cilindri3_4=rbind(subset(auto,cylinders=="3"),subset(auto,cylinders=="4"))
Cilindri5_6=rbind(subset(auto,cylinders=="5"),subset(auto,cylinders=="6"))
Cilindri8=subset(auto,cylinders=="8")

#Campionamento per primo strato
lista=c(1:208)
for (n in 1:49){
  set.seed(532)
  s = sample(lista,n)
}
ccs3_4=Cilindri3_4[s,]

#Campionamento per secondo strato
lista=c(1:87)
for (n in 1:21){
  set.seed(532)
  s = sample(lista,n)
}
ccs5_6=Cilindri5_6[s,]

#Campionamento per terzo strato
lista=c(1:103)
for (n in 1:25){
  set.seed(532)
  s = sample(lista,n)
}
ccs8=Cilindri8[s,]

#Costruzione tabella finale
Stratificazione_cilindri=matrix(nrow=3,ncol=6)
rownames(Stratificazione_cilindri)=c("3-4","5-6","8")
colnames(Stratificazione_cilindri)=c("media_oss_h","n_h","N_h","N_h*media_oss_h","S^2_h","Var(media_oss_h)*W^2_h")

Stratificazione_cilindri[,1]=c(mean(ccs3_4$displacement),
                               mean(ccs5_6$displacement),
                               mean(ccs8$displacement))
Stratificazione_cilindri[,2]=n_h_cilindri
Stratificazione_cilindri[,3]=N_h_cilindri
Stratificazione_cilindri[,4]=Stratificazione_cilindri[,1]*
                             Stratificazione_cilindri[,3]
Stratificazione_cilindri[,5]=c(var(ccs3_4$displacement),
                               var(ccs5_6$displacement),
                               var(ccs8$displacement))
Stratificazione_cilindri[,6]=Stratificazione_cilindri[,5]*Stratificazione_cilindri[,3]^2*(1-Stratificazione_cilindri[,2]/Stratificazione_cilindri[,3])/
                             (398^2*Stratificazione_cilindri[,2]*(1-1/Stratificazione_cilindri[,3]))

Stratificazione_cilindri

risultati_cilindri=matrix(nrow=1,ncol=4)
rownames(risultati_cilindri)=c("Stratificazione cilindri")
colnames(risultati_cilindri)=c("Media stratificata","Media reale",
                               "Media stratificata/Media reale","Var(Media stratificata)")
risultati_cilindri[,1]=c(sum(Stratificazione_cilindri[,4])/N)

risultati_cilindri[,2]=media_displa
risultati_cilindri[,3]=risultati_cilindri[,1]/media_displa
risultati_cilindri[,4]=sum(Stratificazione_cilindri[,6])
risultati_cilindri

#STRATIFICAZIONE PER ORIGIN

#Tabella numerosità per origin
table(auto$origin)
N_h_origin=matrix(c(249,70,79),nrow=1,ncol=3)
colnames(N_h_origin)=c("1","2","3")
rownames(N_h_origin)=c("N_h")
N_h_origin

#Tabella numero di unità da campionare in ogni strato
n_h_origin=n_campione*N_h_origin/N
rownames(n_h_origin)=c("n_h")
n_h_origin=round(n_h_origin,0)
sum(n_h_origin)
n_h_origin

#Campionamento per primo strato
lista=c(1:249)
for (n in 1:59){
  set.seed(532)
  s = sample(lista,n)
}
ccs_o1=Origine1[s,]

#Campionamento per secondo strato
lista=c(1:70)
for (n in 1:17){
  set.seed(532)
  s = sample(lista,n)
}
ccs_o2=Origine2[s,]

#Campionamento per terzo strato
lista=c(1:79)
for (n in 1:19){
  set.seed(532)
  s = sample(lista,n)
}
ccs_o3=Origine3[s,]

#Costruzione tabella finale
Stratificazione_origin=matrix(nrow=3,ncol=6)
rownames(Stratificazione_origin)=c("1","2","3")
colnames(Stratificazione_origin)=c("media_oss_h","n_h","N_h","N_h*media_oss_h",
                                   "S^2_h","Var(media_oss_h)*W^2_h")
Stratificazione_origin[,1]=c(mean(ccs_o1$displacement),mean(ccs_o2$displacement),
                               mean(ccs_o3$displacement))
Stratificazione_origin[,2]=n_h_origin
Stratificazione_origin[,3]=N_h_origin
Stratificazione_origin[,4]=Stratificazione_origin[,1]*Stratificazione_origin[,3]
Stratificazione_origin[,5]=c(var(ccs_o1$displacement),var(ccs_o2$displacement),
                               var(ccs_o3$displacement))
Stratificazione_origin[,6]=Stratificazione_origin[,5]*Stratificazione_origin[,3]^2*(1-Stratificazione_origin[,2]/Stratificazione_origin[,3])/
  (398^2*Stratificazione_origin[,2]*(1-1/Stratificazione_origin[,3]))

Stratificazione_origin

risultati_origin=matrix(nrow=1,ncol=4)
rownames(risultati_origin)=c("Stratificazione origine")
colnames(risultati_origin)=c("Media stratificata","Media reale",
                               "Media stratificata/Media reale","Var(Media stratificata)")
risultati_origin[,1]=(sum(Stratificazione_origin[,4])/N)
risultati_origin[,2]=media_displa
risultati_origin[,3]=risultati_origin[,1]/media_displa
risultati_origin[,4]=sum(Stratificazione_origin[,6])
risultati_origin

#STRATIFICAZIONE PER KM_L

#Dataset divisi per km_l
Consumi1=subset(auto,km_l<=7.5)
Consumi2=subset(auto,km_l>7.5 & km_l<=10)
Consumi3=subset(auto,km_l>10 & km_l<=12.5)
Consumi4=subset(auto,km_l>12.5)

#Tabella numerosità per km_l
N_h_consumi=matrix(c(nrow(Consumi1),nrow(Consumi2),nrow(Consumi3),
                     nrow(Consumi4)),nrow=1,ncol=4)
colnames(N_h_consumi)=c("km_l<=7.5","7.5<km_l<=10","10<km_l<=12.5","km_l>12.5")
rownames(N_h_consumi)=c("N_h")
N_h_consumi

#Tabella numero di unità da campionare in ogni strato
n_h_consumi=n_campione*N_h_consumi/N
rownames(n_h_consumi)=c("n_h")
n_h_consumi=round(n_h_consumi,0)
sum(n_h_consumi)
n_h_consumi

#Campionamento per primo strato
lista=c(1:99)
for (n in 1:24){
  set.seed(532)
  s = sample(lista,n)
}
ccs_cons1=Consumi1[s,]

#Campionamento per secondo strato
lista=c(1:109)
for (n in 1:26){
  set.seed(532)
  s = sample(lista,n)
}
ccs_cons2=Consumi2[s,]

#Campionamento per terzo strato
lista=c(1:93)
for (n in 1:22){
  set.seed(532)
  s = sample(lista,n)
}
ccs_cons3=Consumi3[s,]

#Campionamento per quarto strato
lista=c(1:97)
for (n in 1:23){
  set.seed(532)
  s = sample(lista,n)
}
ccs_cons4=Consumi4[s,]

#Costruzione tabella finale
Stratificazione_consumi=matrix(nrow=4,ncol=6)
rownames(Stratificazione_consumi)=c("km_l<=7.5","7.5<km_l<=10","10<km_l<=12.5",
                                    "km_l>12.5")
colnames(Stratificazione_consumi)=c("media_oss_h","n_h","N_h","N_h*media_oss_h",
                                     "S^2_h","Var(media_oss_h)*W^2_h")
Stratificazione_consumi[,1]=c(mean(ccs_cons1$displacement),
                              mean(ccs_cons2$displacement),
                              mean(ccs_cons3$displacement),
                              mean(ccs_cons4$displacement))
Stratificazione_consumi[,2]=n_h_consumi
Stratificazione_consumi[,3]=N_h_consumi
Stratificazione_consumi[,4]=Stratificazione_consumi[,1]*
                            Stratificazione_consumi[,3]
Stratificazione_consumi[,5]=c(var(ccs_cons1$displacement),
                              var(ccs_cons2$displacement),
                              var(ccs_cons3$displacement),
                              var(ccs_cons4$displacement))
Stratificazione_consumi[,6]=Stratificazione_consumi[,5]*Stratificazione_consumi[,3]^2*(1-Stratificazione_consumi[,2]/Stratificazione_consumi[,3])/
  (398^2*Stratificazione_consumi[,2]*(1-1/Stratificazione_consumi[,3]))

Stratificazione_consumi

risultati_consumi=matrix(nrow=1,ncol=4)
rownames(risultati_consumi)=c("Stratificazione origine")
colnames(risultati_consumi)=c("Media stratificata","Media reale",
                             "Media stratificata/Media reale","Var(media stratificata)")
risultati_consumi[,1]=(sum(Stratificazione_consumi[,4])/N)
risultati_consumi[,2]=media_displa
risultati_consumi[,3]=risultati_consumi[,1]/media_displa
risultati_consumi[,4]=sum(Stratificazione_consumi[,6])
risultati_consumi

#TABELLA RISULTATI OTTENUTI DALLE TRE STRATIFICAZIONI
risultati=matrix(nrow=3,ncol=3)
rownames(risultati)=c("Stratificazione cilindri","Stratificazione origine",
                      "Stratificazione consumi")
colnames(risultati)=c("Media stratificata","Media reale",
                      "Media stratificata/Media reale")
risultati[,1]=c(sum(Stratificazione_cilindri[,4])/N,
                sum(Stratificazione_origin[,4])/N,
                sum(Stratificazione_consumi[,4])/N)
risultati[,2]=media_displa
risultati[,3]=risultati[,1]/media_displa
risultati

#BOOTSTRAP CON CAMPIONAMENTO STRATIFICATO

#Media Totale
media_displa

#Campione utilizzato
campione_strat_consumi=rbind(ccs_cons1,ccs_cons2,ccs_cons3,ccs_cons4)
hist(campione_strat_consumi$displacement,
     main=paste("Frequenza displacement nel campione"),xlab="Displacement")
# Media campionaria
mean(campione_strat_consumi$displacement)

NB <- 10000 #taglia bootstrap
bootstrap_trials=rep(0, NB) # 10000 iterazioni
set.seed(532)
for(i in 1:NB){
  s1=sample(1:95, 40)
  new_sample=campione_strat_consumi[s1,]
  bootstrap_trials[i]=mean(new_sample$displacement)
}

mean(bootstrap_trials) # media bootstrap

par(mfrow=c(1, 1))
hist(bootstrap_trials,main="Istogramma delle medie dei sottocampioni",
     xlab="medie sottocampioni",ylim=c(0,2000),xaxt="n")
axis(1,at=seq(2400,4000,200))
abline(v = media_displa, col = "green",lwd=2)
abline(v = mean(campione_strat_consumi$displacement), col = "red",lwd=2)
abline(v = mean(bootstrap_trials), col = "blue",lwd=2,lty=2)
legend("topright",
       legend = c("Media vera", "Media campione",
                  "Media Bootstrap"),
       col = c("green","red", "blue"),
       lty = c(1, 1, 2),lwd=c(2,2,2))




