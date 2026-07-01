################################################################################
################################################################################
##                    Disciplina de Modelagem                                 ##
##                Aula 11 - Manipulação Algébrica                             ##
##                     Modelos Estruturados                                   ##
################################################################################
################################################################################

########################################################## 
######## Parte 1: programando tempo discreto   ###########
##########################################################

#### Função 1- crescimento exponencial #### 

N <- array(10) # população inicial
# parametros para testar os modelos
r=1.2 
Tempo <- seq(1, 10, by=1)

for (t in Tempo){
  N[t+1] <- N[t]*r
}
N

plot(N, xlab= "Tempo ",ylab= "Tamanho populacional")
plot.ts(N,col= "blue ",xlab= "Tempo ",ylab= "Tamanho populacional")


#### Função 2- Modelo de Ricker #### 

N <- array(10) # população inicial
# parametros para testar os modelos
r=2
k= 50
Tempo <- seq(1, 10, by=1)

for (t in Tempo){
  N[t+1] <- N[t]*exp(r*(1-N[t]/k))
}
N

plot.ts(N,col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")
points(N, col = "red")

#########################################
#### Função 3- Fabonacci estruturado ####

Ni <- array(1) # população inicial imaturos 
Na <- array(0) # população inicial adultos 

Tempo <- seq(1, 20, by=1)

for (t in Tempo){
  Ni[t+1] <- Na[t]
  Na[t+1] <- Na[t] + Ni[t]
}
N <- Na + Ni

N
plot.ts(N,col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")
points(N, col = "red")

matplot(cbind(Ni, Na), type="l", col= c("blue", "red"),xlab= "Tempo ",ylab= "Tamanho populacional")
points(Ni, col = "blue")
points(Na, col = "red")
legend("topright", c("Imaturos", "Adultos"), lty=c(1,2), col=c("blue","red"), box.lwd=0)

#################################################
#### Função 4- LPA (Modelo com 3 estruturas) ####

#LPA (Modelo Larva, Pupa, Adulto)
# Modelo de interação entre 3 subpopulações

#Parâmetros: 
#L, P, A, populações iniciais de Larva, Pupa e Adulto
L <-  70
P <-  30
A <-   70

#C = Canibalismo/ competição interespecífica
#Cel, canibalismo de ovos causado por larvas
#Cea, canibalismo de ovos causado por larvas
#Cpa, competição pupa-adultos 

Cel <-  0.009
Cea <-  0.01
Cpa <-   0.01

# M =  Mortalidade, Ma mortalidade de adultos, Ml mortalidade de larvas 
Ma <-  0.11
Ml <-  0.51
# b = Natalidade de novos indivíduos (convertidos para larvas)
b <-  11

for(t in 1:50)
{
  L[t+1] <-  b*A[t]*exp(-Cel*L[t]-Cea*A[t])
  P[t+1] <-  L[t]*(1-Ml)
  A[t+1] <-  P[t]*exp(-Cpa*A[t])+A[t]*(1-Ma)
}

plot.ts(cbind(L,P,A),col= "blue ",xlab= "Tempo ",ylab= "Tamanho populacional ")

N <- L+A+P 
plot.ts(N,col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")
points(N, col = "red")

matplot(cbind(L, P, A), type="l", col= c("blue", "red", "green"),xlab= "Tempo ",ylab= "Tamanho populacional")
points(L, col = "blue")
points(P, col = "red")
points(A, col = "green")
legend("topright", c("Larvas", "Pupas", "Adultos"), lty=c(1,2), col=c("blue","red", "green"), box.lwd=0)



################################################### 
######## Parte 2: Modelos Matriciais    ###########
###################################################

####################################
#### Função 5- Matriz de Leslie ####

#Pacote para projeção de matrizes popbio
#install.packages("popbio")
library(popbio)

# Criando matriz de projeção 
#Valores para a matriz
valores <- c(0       ,        0, r = 3,
             sa = 0.8,        0,     0, 
             0       ,  sb = 0.5,    0)

#criando a matriz
M1 <- matrix(valores, nrow = 3, ncol = 3, byrow = TRUE)

#criando a população inicial 
N <-c(20, 15, 10)

#Nomes dos estágios
nomes <- c("A", "B", "C")
#Quantos espaços de tempo a serem projetados
Tempo <- 10 

# Usando popbio para calcular os resultados
#?pop.projection

projM1=pop.projection(M1,N,Tempo)

projM1

# Lambda = eigen value = Taxa de crescimento da população 
# stable.stage = proporção de estabilidade 
# stage.vector = Número de indivíduos projetados 
# pop.size = Tamanho populacional total
# pop.changes = Mudança proporcional da população 

#Dar nomes aos estágios
rownames(projM1$stage.vectors) <- nomes
##### Criando o gráfico usando o comando ‘stage.vector.plot’ ####


#Gráfico de projeção populacional
stage.vector.plot(projM1$stage.vectors, proportions = F, 
                  ylab = "abundancia", xlab = "dias", 
                  legend.coords = "topleft", 
                  main = "Projeção da população",
)

matplot(projM1$pop.size, type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)")

# é possível também com "for()" 
Tempo = 10 
RES <- matrix(0, ncol =  Tempo+1, nrow = 3)
RES[,1] <- N
for (t in 1:Tempo) {
  RES[,t+1] <- RES[,t] %*% M1
  
}
RES
########################################
#### Função 6- Matriz de lefkovitch ####

#Valores para a matriz
valores <- c(ga = 0.4, 0, 0, 0, r = 19,
             sa = 0.4, gb = 0.3, 0, 0, 0,  
             0, sb = 0.5, gc = 0.2, 0, 0, 
             0, 0, sc = 0.6, gd = 0.1, 0,
             0, 0, 0, sd = 0.7, se = 0.3)

#criando a matriz
M2 <- matrix(valores, nrow = 5, ncol = 5, byrow = TRUE)

#criando a população inicial 
N <-c(20, 15, 10, 10, 5)

#Nomes dos estágios
nomes <- c("A", "B", "C", "D", "E")
#Quantos espaços de tempo a serem projetados
Tempo <- 50 

# Usando popbio para calcular os resultados
#?pop.projection

projM2=pop.projection(M2,N,Tempo)

projM2

#Dar nomes aos estágios
rownames(projM2$stage.vectors) <- nomes

#Gráfico de projeção populacional
stage.vector.plot(projM2$stage.vectors, proportions = F, 
                  ylab = "abundancia", xlab = "dias", 
                  legend.coords = "topleft", 
                  main = "Projeção da população",
)

matplot(projM2$pop.size, type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)")


##############################
#### Função 7- Matriz LPA #### 

## Problema!!!!! 
## Popbio roda todos espaços de tempo simultaneamente
## Mesmo problema das equações diferenciais/ deSolve.

#Primeiro, separar parâmetros Fixos dos variáveis 
L <- array(70)
P <- array(30)
A <- array(70)

b <-  11
Cel <-  0.009
Cea <-  0.01
Cpa <-   0.01
Ma <-  0.11
Ml <-  0.51

Tempo <- 50

for(t in 1:Tempo){
# Parâmetros que variam ao longo do tempo 

perdaL <- exp(-Cel*L[t]-Cea*A[t])
perdaP <- exp(-Cpa*A[t])

N <- c(L[t], P[t], A[t])
#Valores para a matriz
valores <- c(0, 0, b*perdaL,
             1-Ml, 0, 0,   
             0, perdaP, 1-Ma)

#criando a matriz
M3 <- matrix(valores, nrow = 3, ncol = 3, byrow = TRUE)

projM3=pop.projection(M3,N,2)

L[t+1] = projM3$stage.vectors[1,2]
P[t+1] = projM3$stage.vectors[2,2]
A[t+1] = projM3$stage.vectors[3,2]
}

L
P
A
N <- as.matrix (rbind(L,P,A))
Ntotal <- L+P+A
#Gráfico de projeção populacional
stage.vector.plot(N, proportions = F, 
                  ylab = "abundancia", xlab = "dias", 
                  legend.coords = "topleft", 
                  main = "Projeção da população",
)

plot.ts(Ntotal,col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")
points(Ntotal, col = "red")

matplot(cbind(L,P,A), type="l", col= c("blue", "red", "green"),xlab= "Tempo ",ylab= "Tamanho populacional")
points(L, col = "blue")
points(P, col = "red")
points(A, col = "green")
legend("topright", c("Larvas", "Pupas", "Adultos"), lty=c(1,2), col=c("blue","red", "green"), box.lwd=0)

######################################################## 
######## Parte 2: Modelos Epidemiológicos    ###########
########################################################

##############################
#### Função 8- Modelo SIR #### 

require(deSolve)

SIR <- function (Tempo, pops, parametros) {
  with(as.list(c(pops, parametros)),{
    
    DS = -beta*S*I  
    DI = beta*S*I - gama*I
    DR = gama*I
    return(list(c(DS, DI, DR)))
  })
}

parametros <- c(beta = 0.008, gama = 0.15) #Beta = taxa de infeção, gama = recuperação
pops <- c(S=198, I=2, R= 0) # Suscetíveis (S), Infectados (I), Recuperados (R)
time <- seq(0, 30, by=1)

output <- as.data.frame( ode(func=SIR, y=pops, parms=parametros, times=time) )


matplot(output[,-1], type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red", "green"))
legend("topright", c("Suscetíveis", "Infectados", "Recuperados"), lty=c(1,2), col=c("blue","red", "green"), box.lwd=0)

################################################### 
######## Parte 3: Estrutura Espacial    ###########
###################################################

######## Função 9: Estrutura espacial 3 pontos  ###########
Na <- array(10) # população inicial no ponto A 
Nb <- array(7) # população inicial no ponto B
Nc <- array(5) # população inicial no ponto C

# parametros para testar os modelos
ra=2.3
rb=2.0
rc=1.5

ka= 450
kb= 400
kc= 350

#Parâmetros de movimentação 
Ma = 1.1
Mb = 1.3
Mc = 1.5

Tempo <- seq(1, 100, by=1)

for (t in Tempo){
  Na[t+1] <- Na[t]*exp(ra*(1-Na[t]/ka)) - Ma*Na + 0.7*(Mb*Nb) + 0.7*(Mc*Nc)
  
  Nb[t+1] <- Nb[t]*exp(rb*(1-Nb[t]/kb)) - Mc*Nc + 0.5*(Ma*Na) + 0.3*(Mc*Nc)
  
  Nc[t+1] <- Nc[t]*exp(rc*(1-Nc[t]/kc)) - Mc*Nc + 0.3*(Mb*Nb) + 0.5*(Ma*Na)
  
}



matplot(cbind(Na,Nb,Nc), type="l", xlab="Tempo (t)", ylab="Tamanho populacional(N)", col=c("blue","red","green"))
legend("topright", c("Ilha A", "Ilha B", "Ilha C"), lty=c(1,2), col=c("blue","red", "green"), box.lwd=0)


plot.ts(cbind(Na, Nb, Nc),col= "blue",xlab= "Tempo ",ylab= "Tamanho populacional")



######## Função 10: PDE 1D    ###########
# Load required packages
library(ReacTran)
library(deSolve)
library(ggplot2)
library(reshape2)

# Parameters
parms <- list(
  r = 0.7,     # Crescimento populacional
  D = 5,       # Coeficiente de difusão (m²/day)
  esp = 100,       # Tamanho total do espaço (m) - 100 m
  np = 10,        # Número de pontos de observação no espaço 
  dx = 100 / 10,  # Razão espaço por ponto (esp/np) - 10 m
  K = 200 # capacidade de suporte
  )

# Grid Espacial
x <- seq(0, parms$esp, length.out = parms$np)
plot(as.matrix(x))

# Condição inicial para insetos
Itot <- rep(0, parms$np)     # Grid dos afídeos (10 pontos)
Itot[5:6] <- 50             # Populações iniciais(centeradas entre 50-60 m)

plot(Itot)
plot(as.matrix(Itot),col=c('white', 'red'))
yInsect <- Itot
# Tempo
times <- seq(0, 20, by = 0.1)

# Função PDE - Reação Difusão 
readif <- function(t, y, parms) {
  I1 <- y
  
  with(as.list(parms), {

    # Adinamica de insetos (reação/crescimento + difusão/movimento)
    reaction_I1 <-  r * I1 * ((K-I1)/K) 
    diffusion_I1 <- tran.1D(C = I1, D = D, dx = dx)$dC
    dI1 <- reaction_I1 + diffusion_I1
    
    return(list(c(dI1)))
  })
}

## Output usando deSolve: ode.1D
output <- ode.1D(y = yInsect, times = times, func = readif, 
                 parms = parms, nspec = 1, dimens = parms$np, method = "rk4")

#oraganização de dados para Data.frame 
matrix_visual <- output  
df_visual <- melt(matrix_visual, varnames = c("time", "x"), value.name = "density")
df_visual$time <- times[df_visual$time]

# Gráfico para visualização  
p1 <- ggplot(df_visual, aes(x = time, y = x, fill = density)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "red") +
  labs(x = "Tempo (dias)", y = "Posição ", 
       fill = "Densidade Populacional", 
       title = "Distribuição espacial de insetos") +
  theme_minimal() +
  theme(legend.position = "bottom")
p1

