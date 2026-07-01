################################################################################
################################################################################
##                    Disciplina de Modelagem                                 ##
##                 Aula 12 - Automatos Celulares                              ##
################################################################################
################################################################################

#################################################### 
######## Parte 1: Estocasticidade e RGN  ###########
####################################################

# Distribuições estatísticas no R  seguem um padrão: 
# comando "d+ distribuição" - curva da distribuição (densidade) *
# comando "p+ distribuição" - probabilidade de valores
# comando "q+ distribuição" - probabilidade acumulada 
# comando "r+ distribuição" - Gera números aleatórios dentro da distribuição **

### NOTA: Para usar a distribuição é preciso ter os valores dos parâmetros. 
## EX: Distribuição normal (norm), precisa de Média + Desvio Padrão 
## Distribuição uniforme (unif), precisa do intervalo de valores
## Distribuição poisson (pois), precisa do valor de lambda (média ou dp)
## Distribuição binomial/bernouli (binom), precisa da probabilidade de evento
# Testes com a distribuição normal: 
?dnorm
curve(dnorm(x), from = -2, to = 2)
rnorm(3)

# se quisermos adaptar o intervalo: 
curve(dnorm(x, mean = 10, sd = 4), from = -10, to = 30)
rnorm(1, mean = 10, sd = 4)

#multiplos valores aleatórios:
rnorm(20, mean = 10, sd = 4)

## Testes com distribuição uniforme 

curve(dunif(x, 0,1))

# exemplo: crescimento (r) varia entre 0.5 e 1.2
r = runif(1, 0.5, 1.2)

r

#alternativa para runif: sample
?sample
sample(1:100, 5)
### Se os valores variam, como os leitores podem replicar resultados? 

#comando set.seed(), fixa a geração de valores aleatórios a uma "semente" 
rnorm(10)

set.seed(1)
rnorm(10)
rnorm(1)

set.seed(1996)
rnorm(10)
rnorm(1)


######################################################## 
######## Parte 2: Representação de paisagem  ###########
########################################################

library(plot.matrix)
library(ggplot2)
require(deSolve)

L <- 20
C <- 20

###Paisagem Homogênea####
Paisagem <- matrix(0, L, C)
plot(Paisagem,col= 'green')

Paisagem <- matrix("Soja", L, C)
plot(Paisagem,col= 'green')


# Paisagens em faixas 
Faixas <- matrix(0, L, C)

#Para cada linha (for each value of x in lines)
for (x in seq(1, L, 1)) {
  #Para cada coluna (for each value of y in colums)
  for (y in seq(1, C, 1)){
    # Nested 'for()', cada combinação de x,y; faz com que os dois loops corram
    #todo o grid
    
    # se a linha for um valor múltiplo de 2 (par), será considerado planta 2 
    if ((x %% 2) == 0){
      Faixas [x,y] <- 2
    } else {
      # se a linha for ímpar, será considerado valor 1 
      Faixas [x,y] <- 1
    }  
  }
}

plot(Faixas,col=c('blue', 'green'))
Faixas[seq(2,20,2),] = 2

# Paisagens em quadrantes 

Quad <- matrix(0, L, C)


for (x in seq(1, L, 1)) {
  for (y in seq(1, C, 1)){

    # Condição para os quadrantes
    if (((x <= 10 & y <=10)| (x >= 11 & y >=11)) == 0){
      Quad [x,y] <- 2
    } else {
      Quad [x,y] <- 1
    }  
  }
}

plot(Quad,col=c('blue', 'green'))

# Paisagens aleatórias 

set.seed(30)
Rand <- matrix(0, L, C)

for (x in seq(1, L, 1)) {
  for (y in seq(1, C, 1)){
    
    # Condição para os Randrantes
    if (rbinom(1,1,0.5) == 0){
      # alternativa 
      #if (runif(1,0,1)) < 0.5){
      Rand [x,y] <- 2
    } else {
      Rand [x,y] <- 1
    }  
  }
}

plot(Rand,col=c('blue', 'green'))

### Exemplo 1: Desafio 3 

#População inicial: 20 indivíduos
#Crescimento r = 0.5; (1.5 para tempo discreto) 
#Capacidade de suporte = 100 
#Indivíduos se movem quando população chega ao limite (100) 

land <- matrix(0, 3, 3)
land[2,2] <- 20
land
plot(land)

r = 1.5 
k = 100
res <- list()
res[[1]] <- land
for( t in 1:20){
for (x in seq(1, 3, 1)) {
  for (y in seq(1, 3, 1)){
#crescimento populacional em cada célula
    land[x,y] <- land[x,y]*exp(r*(1-land[x,y]/k))
#movimento se número de indivíduos > 100     
    if(land[x,y] >= k){
      
      #possíveis vizinhanças
      px <- c(x,x+c(1,-1)[which(x+c(1,-1) > 0 & x+c(1,-1) < 4)])
      py <- c(y,y+c(1,-1)[which(y+c(1,-1) > 0 & y+c(1,-1) < 4)])
     # print(px)
     # print(py)
      #aleatorizando novas coordenadas do movimento
      novo_x <- sample(px,1)
      novo_y <- sample(py,1)
      
      #número de indivíduos saíndo 

      land[x,y] = land[x,y] - 20
      land[novo_x, novo_y] = land[novo_x, novo_y] + 20
    }
    
  }}
  
res[[t+1]] = land  }

for(n in seq(1,20)){
  plot(res[[n]])
}


### Exemplo 2, integrando equações 
###Paisagem####
library(deSolve)
L = 20
C= 20
Paisagem <- matrix(0, L, C)


for (x in seq(1, L, 1)) {
  for (y in seq(1, C, 1)){
    if ((x %% 2) == 0){
      Paisagem [x,y] <- 2
    } else {
      Paisagem [x,y] <- 1
    }  
  }
}


plot(Paisagem,col=c('blue', 'green'))


###Funções#### 
MCL <- function (time, pops, params) {
  with(as.list(c(pops, params)), {
    
    DH = H*rh*((kh-H)/kh)  
    
    return(list(DH))
  })
}    

#parâmetros para planta 1
params1 <- c(rh=1.04, kh=5)

#parâmetros para planta 2
params2 <- c(rh=1.25, kh=10)


pops <- c(H=3) 
time <- seq(0, 20, by=1)


####Colonização no dia 20####
pragas <- matrix(0, L, C)
plot(pragas)

for(x in seq(1,L,1)){
  
  for(y in seq(1,C,1)){
    if (Paisagem[x,y]==1){
      params <- params1
      output <- as.data.frame( ode(func=MCL, y=pops, parms=params, times=time) )
      pragas[x,y] = output$H[21]
      
    }
    else {
      params <- params2
      output <- as.data.frame( ode(func=MCL, y=pops, parms=params, times=time) )
      pragas[x,y] = output$H[21]
    }
  }
}


plot(pragas)

#####################################################
# Considerando uma população inicial de 3 indivíduos por planta, 
# é possível observar que no dia 20, terão 10 indivíduos em cada planta da cultura 2, e 5 indivíduos para a cultura 1
# é possível observar qualquer data entre os primeiros 20 dias trocando o valor de output$H, (dia de interesse +1), já que o valor 1 é a condição inicial (dia 0)

# Exemplo: Landscape Ecology

landscape <- matrix("c1", 20, 20) #Condição inicial matrix("conjunto de dados",n linhas, n col)


# Distribuição aleatória 
for (i in 1:20) { 
  for (j in 1:20){ 
    rand <- runif (1,0,1) #aleatorizado de acordo com uma distribuição uniforme 
    if (rand < 0.5){ # probabilidade igual entre plantação 1 e 2, 50/50 
      landscape [i,j] <- "c1" #crop 1 
    }else {
      landscape [i,j] <- "c2" #crop 2
    }
  }
}
plot(landscape, col = c("green", "blue"))


### Infestação inicial 


ovos <- matrix(0,20,20)
larvas <- matrix(0,20,20)
pupas <- matrix(0,20,20)
adultos <- matrix(0,20,20)

# O que fazer para evitar reamostragem? 
# atualização síncrona#
novos_adultos <- matrix(0,20,20) # matrix auxiliar 


#posição dos insetos 
for (x in seq(1,20,1)){  #ponto de escolha da posição, posição 10 vertical, e horizontal 
  for (y in seq(1,20,1)){
    adultos[x,y] <- 100
    ovos[x,y] <- 20
    larvas[x,y] <- 20
    pupas[x,y] <- 20
  }
}


plot(adultos)

### Exemplo com dados reais: 
## Modeling moviment of hosts and their respective NEs in crop area (Weber et al., 2022)


#vetores para armazenar os estagios e suas populações 
ep <- rep (0,50)
lp <- rep (0,50)
pp <- rep (0,50)
ap <- rep (0,50) 


#Simulation <- passagem de tempo 
#x e y, espaço 
for (simulations in 1:50){ 
  for (x in seq(1,20,1)) { 
    for (y in seq(1,20,1)){
      
      # Dinamica de ovos 
      if (ovos[x,y] >=1){
        rand <- runif(1,0,1)
        if(rand < 0.4) { #Mortalidade de ovos
          ovos [x,y] <- 0 
        }else if (rand < 0.4 + 0.2){ #transição ovo larva  
          larvas[x,y] <- larvas[x,y] + ovos [x,y]
          ovos[x,y] <- 0
        }
      }
      # Dinamica de larvas
      if (larvas[x,y] >=1){
        rand <- runif(1,0,1)
        if(rand < 0.3) { #Mortalidade de larvas
          larvas [x,y] <- 0 
        }else if (rand < 0.3 + 0.1){ #transição larva pupa 
          pupas[x,y] <- pupas[x,y] + larvas [x,y]
          larvas[x,y] <- 0
        }
      }
      # Dinamica de pupas
      if (pupas[x,y] >=1){
        rand <- runif(1,0,1)
        if(rand < 0.3) { #Mortalidade de pupas
          pupas [x,y] <- 0 
        }else if (rand < 0.3 + 0.1){ #transição  pupa - adulto 
          adultos[x,y] <- adultos[x,y] + pupas [x,y]
          pupas[x,y] <- 0
        }
      }
      #Dinâmica de adultos 
      
      if (adultos[x,y] >=1){
        rand <- runif(1,0,1)
        if(rand < 0.3) { #Mortalidade de adultos
          adultos [x,y] <- 0 
        }else if (rand < 0.3 + 0.6){ #oviposição
          ovos[x,y] <- ovos[x,y] + 20 * 0.5 * adultos[x,y]
        }
      }
      
      ### Movimentação dos insetos (ainda dentro da simulação)
      if(adultos[x,y] >= 1){
        aux <- adultos[x,y]
        for (n in 1:aux){ 
          novo_x <- ceiling(runif(1,0,1)*20) #nova posição X
          novo_y <- ceiling(runif(1,0,1)*20) #nova posição Y 
          
          #alocando a movimentação em outra matriz, evitando a movimentação do 
          #mesmo indivíduo multiplas vezes
          adultos[x,y] <- adultos [x,y] -1
          novos_adultos[novo_x, novo_y] <- novos_adultos[novo_x, novo_y] +1 
        }
      }
    }
  }
  adultos <- novos_adultos#atualizando os valores das matrizes 
  novos_adultos <- matrix(0,20,20) #resetar a matriz auxiliar
}


par(mar=c(3.1, 2.1, 1, 4.1))
plot(adultos, asp=TRUE, border = NA,
     breaks=range(adultos))
plot(pupas, asp=TRUE, border = NA,
     breaks=range(pupas))
plot(larvas, asp=TRUE, border = NA,
     breaks=range(larvas))
plot(ovos, asp=TRUE, border = NA,
     breaks=range(ovos))


