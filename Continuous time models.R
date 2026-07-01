################################################################################
################################################################################
##                    Disciplina de Modelagem                                 ##
##                Aula 10 - Manipulação Algébrica                             ##
##                      Modelos Contínuos                                     ##
################################################################################
################################################################################

########################################################## 
######## Parte 1: deSolve e escrevendo modelos ###########
##########################################################

# primeiro abrir o pacote deSolve
# caso não esteja instalado ainda: install.packages("deSolve")
require(deSolve)

# como deSolve funciona? 
?deSolve

# Principal comando: ode()
?ode
# Componentes do comando: ode(y, times, func, parms, method)
# y <- População inicial (normalmente chamamos N0 ou N1)
# times <- passagem de tempo (normalmente a sequencia)
# func <- função matemática (equação diferencial)
# parms <- parâmetros (variáveis como crescimento "r", capacidade de suporte "k")

# methods <- como o deSolve vai resolver as equações 
# default "lsoda", melhor aproximação "rk4" 
# por conveniência, vamos continuar com o default 



#### Funcao 1: Crescimento populacional exponencial em tempo continuo ########

MCE <- function (Tempo, pops, parametros) {
  with(as.list(c(pops, parametros)),{
    
    DN = N*r  
    
    return(list(DN))
  })
}
### Parametros teste
parametros <- c(r=0.2) # parametros para testar os modelos
pops <- c(N=100) # Populacoes iniciais Herbivoros (N) 
Tempo <- seq(0, 30, by=1)


output <- as.data.frame( 
  ode(func=MCE, 
      y=pops, 
      parms=parametros, 
      times=Tempo)
)

#resultados
output

#visualização gráfica- matplot, plot, plot.ts 

plot(output, type="l", xlab="Tempo (t)", ylab="População inicial (N)")

matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="População inicial (N)")

plot.ts(output[,-1], type="l", xlab="Tempo (t)", ylab="População inicial (N)")

###############################################################
#### Funcao 2: Crescimento populacional continuo logistico#####
# (adiciona limitacao de acordo com o tamanho da populacao)
MCL <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    
    DN = N*r*((K-N)/K)  
    
    return(list(DN))
  })
}    


parametros <- c(r=0.2, K=1000) # parametros para testar os modelos k(capacidade de suporte)
pops <- c(N=3000) # Populacoes iniciais 
time <- seq(0, 100, by= 1)


output <- as.data.frame( ode(func=MCL, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Time (t)", ylab="Population Size (N)")

#### Função 1b- crescimento exponencial em tempo discreto #### 

N <- array(10) # população inicial
# parametros para testar os modelos
r=1.2 
Tempo <- seq(1, 10, by=1)

for (t in Tempo){
  N[t+1] <- N[t]*r
  if(t == 5) N[t+1] = 0 
}
N

plot(N, xlab= "Tempo ",ylab= "Tamanho populacional")
plot.ts(N,col= "blue ",xlab= "Tempo ",ylab= "Tamanho populacional")


#### Função 2b- Modelo de Ricker #### Crescimento limitado em tempo discreto

N <- array(10) # população inicial
# parametros para testar os modelos
r=2.3
k= 50
Tempo <- seq(1, 10, by=1)

for (t in Tempo){
  N[t+1] <- N[t]*exp(r*(1-N[t]/k))
}
N

plot.ts(N,col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")
points(N, col = "red")


##############################################################    
#### Funcao 3: Competicao intrespecifica ###################
# (adiciona taxas de interferencias entre especies)


Mci <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DNa = Na*ra*((Ka - Na - (ib*Nb))/Ka) # Herb. 1
    DNb = Nb*rb*((Kb - Nb - (ia*Na))/Kb) # Herb. 2
    return(list(c(DNa, DNb)))
  })
}


parametros <- c(rb=0.5, ra=2.0, ia=0.5, ib=1.7, Ka=300, Kb=300) # parametros ia/b (interferencia)
pops <- c(Na=100, Nb=80) # Populacoes iniciais (Na) Herbivoro 1, (Nb) Herbivoro 2
time <- seq(0, 100, by=0.1)


output <- as.data.frame( ode(func=Mci, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros 1", "Herbivoros 2"), lty=c(1,2), col=c("blue","red"), box.lwd=0)


############################################################## 
#### Funcao 4: Modelo Predador-presa basica #################
# (adiciona taxas de encontro para interacao predador-presa )


Mpp <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DN = N*r - (a* N * P) # Herb. 1
    DP = P*(-d) + (a*N*P*g) # Predador
    return(list(c(DN, DP)))
  })
}


parametros <- c(d=0.6, r=1.2, a= 0.3, g= 1) # a( taxa de ataque), g(ganho do predador)
pops <- c(N=20, P=5) # Populacoes iniciais (N) Herbivoro 1, (P) Presa
time <- seq(0, 1000, by=1)


output <- as.data.frame( ode(func=Mpp, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))

legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)

matplot(output$P, output$N , type="l", xlab="Predadores", ylab="Presas")

############################################################## 
#### Funcao 4b: Modelo Predador-presa dependente da densidade#
# (adiciona taxas de encontro para interacao predador-presa )


Mppd <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DN = N*r*((K - N)/K)- (a* N * P) # Herb. 1
    DP = P*(-d) + (a*N*P) # Predador
    return(list(c(DN, DP)))
  })
}


parametros <- c(d=0.5, r=2, a= 0.3, K= 200) 
pops <- c(N=20, P=10) # Populacoes iniciais (N) Herbivoro, (P) Predador
time <- seq(0, 100, by=1)


output <- as.data.frame( ode(func=Mppd, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))

legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)


############################################################## 
#### Funcao 4c: Modelo Predador-presa theta ##################
# (adiciona função theta de crescimento )


Mppt <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DN = N*r*(1-((N/K)^theta)) - a*P*N # presa
    DP = a*N*P - P*d  # predador
    return(list(c(DN, DP)))
  })
}

parametros <- c(r=2.0, d=1.4, a=0.05, K=200, theta=3) # parametros
# theta = limitador de cescimendo, desacelera o crescimento conforme a população chega no limite K 
pops <- c(N=100, P=10) # Populacoes iniciais (N) Presa, (P) Predador

time <- seq(0, 100, by=0.1)


output <- as.data.frame( ode(func=Mppt, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)


################################################################## 
#### Funcao 5: Modelo Predador-presa com resposta  funcional2 ####
# (adiciona resposta funcional/ tempo de manuseio)


Mrf <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DN = N*r* ((K - N)/K) - ((a*N)/ (1 + a*N*Tm))*P # Herb.
    DP = P*(-d) + (g*a*N/ (1 + a*N*Tm))*P # Predador
    return(list(c(DN, DP)))
  })
}


parametros <- c(d=0.5, r=0.9, K=80, a= 0.3, Tm=0.9, g=0.5) # parametros Tm (tempo de manuseio)
pops <- c(N=10, P=2) # Populacoes iniciais (N) Herbivoro , (P) Presa
time <- seq(0, 150, by=1)


output <- as.data.frame( ode(func=Mrf, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)




##############################################################         
#### Funcao 6: Predacao intraguilda ##########################
# (Junta os modelos predador-presa e competicao com um dos herbívoros tendo a capacidade de predar o outro)


Mpi <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DNa = Na*ra*((Ka - Na - (ib*Nb))/Ka) - L*Na*Nb # Herb. 1
    DNb = Nb*rb*((Kb - Nb - (ia*Na))/Kb) + W*Na*Nb # Herb. 2
    return(list(c(DNa, DNb)))
  })
}


parametros <- c(rb=0.3, ra=4, ia=3.3, ib=0.1, Ka=500, Kb=130, L=0.005, W=0.01) # parametros L/W (perda e ganho de acordo com a taxa de encontro) 
pops <- c(Na=300, Nb=30)


# Populacoes iniciais (Na) Herbivoro 1, (Nb) Herbivoro 2
time <- seq(0, 100, by=1)


output <- as.data.frame( ode(func=Mpi, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros 1", "Herbivoros 2"), lty=c(1,2), col=c("blue","red"), box.lwd=0)


########################################################## 
######## Parte 2: Sensibilidade de parâmetros  ###########
##########################################################

### Exemplo 1: 

MCL <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    
    DN = N*r*((k-N)/k)  
    
    return(list(DN))
  })
}    


parametros <- c(r=0.2, k=3000) # parametros para testar os modelos k(capacidade de suporte)
pops <- c(N=1000) # Populacoes iniciais 
time <- seq(0, 100, by= 1)


output <- as.data.frame( ode(func=MCL, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Time (t)", ylab="Population Size (N)")

resultados <- list()

# loop para sensibilidade de r - dinamica geral 
for(teste in seq(-1, 1, 0.5)) {
  parametros <- c(r=teste, k=3000) 

  output <- as.data.frame( ode(func=MCL, y=pops, parms=parametros, times=time) )
  
resultados[[as.character(teste)]] <- output  
  }

plot(resultados[["0.5"]], type="l", xlab="Time (t)", ylab="Population Size (N)")

### Loop para identificar quão rápido o modelo chega em K 

subset(output, output$N == parametros["k"])  
min(subset(output, output$N == parametros["k"])$time, 102)
res <- array()
for(teste in seq(-1, 1, 0.2)) {
  parametros <- c(r=teste, k=3000) 
  
  output <- as.data.frame( ode(func=MCL, y=pops, parms=parametros, times=time) )
  
  res[as.character(teste)] <- min(subset(output, output$N == parametros["k"])$time, 102)
}
res <- res[-1]
res
matplot(res, type="l", x = seq(-1, 1, 0.2), ylab = "Tempo em que N = K", xlab = "valores de r")


#### Exemplo 2, usando respostas lógicas #### 

MCE <- function (Tempo, pops, parametros) {
  with(as.list(c(pops, parametros)),{
    
    DN = N*r  
    
    return(list(DN))
  })
}
# Usando Loops para testar valores de r
# Objetivo: identificar quando valores de r levam a crescimento 

pops <- c(N=100) 
Tempo <- seq(0, 10, by=1)

nms <- list (as.character(seq(-2,2,0.2)))

result <- array(, dim = 21, dimnames = nms)

for( teste in seq(-2,2, 0.2)){
parametros <- c(r=teste) 


output <- as.data.frame( 
  ode(func=MCE, 
      y=pops, 
      parms=parametros, 
      times=Tempo)
)
# Usando população final - população inicial 
# Se houve crescimento: Resultado positivo 
# se não houve crescimento: resultado negativo

if (output[10,-1] - output[1,-1] <=0) {
result[as.character(teste)] <- "Negativo"
} else {result[as.character(teste)] <- "Positivo"}
}

result


#### Exemplo 3: testando dois parâmetros ao mesmo tempo ####

#### Funcao 4c: Modelo Predador-presa theta ##################

Mppt <- function (time, pops, parametros) {
  with(as.list(c(pops, parametros)), {
    DN = N*r*(1-((N/K)^theta)) - a*P*N # presa
    DP = a*N*P*g - P*d # predador
    return(list(c(DN, DP)))
  })
}
parametros <- c(r=3.0, d=2, a=0.06, K=300, g = 0.5, theta=4) # parametros
pops <- c(N=100, P=10) 
time <- seq(0, 100, by=0.1)
output <- as.data.frame( ode(func=Mppt, y=pops, parms=parametros, times=time) )

matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)

## Sensibilidade: resultado total e média de presas 

resultados <- list()

  #teste 1 - Mortalidade d 
mortalidades <-  seq(0.5,2, 0.1)

  #teste 2 - taxa de ataque a 
ataque <- seq(0.01,0.1, 0.01)

nms <- list( ataque,  mortalidades)
res_med <- matrix(ncol = length(mortalidades), nrow = length(ataque), dimnames = nms)
  
res_med
comb =1 
## Loop da análise de sensibilidade 
for (teste1 in mortalidades) {
  for (teste2 in ataque) {

    parametros <- c(r=3.0, d=teste1, a=teste2, K=300, g = 0.5, theta=4) 
    pops <- c(N=100, P=10) 
    time <- seq(0, 100, by=0.1)
    output <- as.data.frame( ode(func=Mppt, y=pops, parms=parametros, times=time) )
    
    output <- output[,-1]

    resultados[[comb]] <- output
    
    comb = comb+1 
    
    res_med[as.character(teste2), as.character(teste1)] <- mean(output$N)
    }}

## Observando resultados:
library(ggalign)
library(ggplot2)
ggheatmap(res_med) +
  scale_fill_gradient2(low = "blue", mid= "white", high = "red")+ 
  theme_bw()+
  ylab("Taxas de ataque")+ 
  xlab("Mortalidades")+
  coord_equal() 

### Resultados gerais
matplot(resultados[[2]], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red"))
legend("topright", c("Herbivoros", "Predadores"), lty=c(1,2), col=c("blue","red"), box.lwd=0)

