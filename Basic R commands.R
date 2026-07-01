################################################################################
################################################################################
##                        Disciplina de Modelagem                             ##
##                        Aula 9 - Introdução ao R                            ##
################################################################################
################################################################################

########################################################## 
########### Parte 1: Operações e Objetos #################
##########################################################


## Comandos matemáticos básicos ## 

1+1 # soma +
2-1 # subtração -  
2*2 # multiplicação * 
2/2 # divisão /
3^2 # exponencial 
sqrt(9) #raiz quadrada: sqrt() alternativa: ^(1/x), onde x é o valor da raíz ex:
27^(1/3) #raíz cubica de 27

## Comandos de comparação. Podem ser importantes para aplicar condições ## 
# Comparação de Igual e diferente 
0 == 0
1 != 0
1 != 1

# Comparação Maior e menor 
2 > 0 
2 < 0

# Sobra de divisões %% 

3%%2

6%%2

# Prioridade de resolução 
# 1º sqrt(), ^; 2º * e /; 3º 
#exemplo. 2*3^2 
2*3^2
((2*3)^2)

##### TIPOS DE DADOS #### 
#é possível descobrir o tipo de um dado com typeof()

#Numérico
59 

#Character 
"Batata"
typeof("Batata")

#Logico 
typeof(TRUE)

## Fatores 
fatores <- c("A", "B", "C")

typeof(fatores)

### comandos as.XXX (as.numeric, as.character... etc) muda o tipo do dado 

fatores <- as.factor(fatores)
typeof(fatores)
summary(fatores)


#####################
###### Vetores ######
#####################

#alocar valores a um Vetor " = " ou " <- "
a = 2 
b <- 2

a
b

#alocando múltiplos valores. commando "c()" " , " separa valores em um vetor 
a = c(1, 2, 3.3)
a

#sequencias grandes de valores unitários " : " 
a = 1:100
a

# maior liberdade para definir sequências " seq() "
?seq
seq(from =3, to =39, by = 3)
seq(0,1,0.2)

b <- seq(0,1,0.2)
b

#vetores NÃO podem ter diversos tipos de dados 
c <- c(0:6, seq(0,2,0.2), "batata")
c
#comando C() converge os dados para um único tipo
typeof(c)



#Alocar nomes a valores de um vetor
#Exemplo, parametros de crescimento populacional r = 0.4, mortalidade m = 0.2
# capacidade de suporte k = 100.
parametros <- c(0.4, 0.2, 100)
parametros <- c("r" = 0.4,"m" = 0.2, "k" = 100)

#posição em um vetor ou objeto "[]"
#baseado no número da posição 
parametros[1]
parametros[2]

#baseado no nome do valor 
parametros["k"]

## Outros exemplos 
sequencia <- seq(0,100, 0.3)
sequencia[75]

sequencia[1:100]

#### Operações com vetores 

sequencia/0.3

sequencia +0.3


sequencia < 25

(sequencia %% 2) == 0 

# Operações entre vetores. 
#Aviso caso os vetores sejam de tamanhos diferentes 
sequencia + b

# Operações são feitas de maneira correta quando vetores tem mesmo tamanho 

sequencia + sequencia 

### Conjunto de operações Para vetores 
## Soma sum()
sum(sequencia)

## Média mean()
mean(sequencia)

## máximo e mínimo max() e min()
max(sequencia)
min(sequencia)

#tamanho do vetor length()
length(sequencia)

#sumário dos valores de posição summary()
summary(sequencia)

plot(sequencia)
### é possíivel adicionar valores a um vetor 
a
#adicionando 101 ao vetor "a"
a <- c(a, 101)
a

##### ARRAY ####
#array cria um vetor 
y <- array()

y <- c(y, 1)
y <- c(y, 2)
y[]


######################
###### Matrizes ######
######################

#Objeto de 2 dimenções 
# mesma característica do vetor, todos os dados são do mesmo tipo 
# Comando matrix()
?matrix()

#Organização default por coluna 
M <- matrix(1:4, nrow = 2, ncol =2)
M

#Organização por linha 
M <- matrix(1:4, nrow = 2, ncol =2, byrow = TRUE)
M

# Matrizes diagonais  diag() 
I <- diag(1, nrow = 3)
I

#### Operações com matrizes 
## Dados por posição []
#IMPORTANTE: Matrizes tem 2 dimenções, é necessário dois valores de posição X e Y 
#[LINHA, COLUNA]
M
M[1,1]
M[1,2]

#Todos os valores de uma linha ou coluna 
M[,2]
M[2,]

vetorM <- M[2,]
vetorM

# Comando importante para matrizes eigen() - Valor representativo da matriz 
eigen(M)

########################
###### Data Frame ######
########################

#Abrindo dataframe  pré-carregado do R
data("iris")
head(iris)

## Estrutura parecida com Matrizes, mas acomoda diferentes tipos de dados 
## Usar $ para ver cada coluna 
iris$Species
#outras medidas de posição ainda funcionam 
iris[4,5]

iris[1:10,]

iris[1:10, -5]

iris[,5] == "setosa"

iris[iris[,5] == "setosa", ]

dados_setosa <- iris[iris[,5] == "setosa", ]

summary(dados_setosa)

#outra forma de extrair dados: subset()

subset(iris, iris$Species == "versicolor")

dados_versicolor <- subset(iris, iris$Species == "versicolor") 
summary(dados_versicolor)

plot(iris)
####################
###### Listas ######
####################

##Listas são focadas em armazenamento de objetos
#podem conter vetores, valores, dataframes, matrizes, etc. 
#Comando list()

lista <- list(sequencia = sequencia, 
        a = a, 
        c, 
        dados_iris = iris, 
        Matriz = M,
        numero = 3)

### Posição de um objeto na lista é marcado por [[]]

lista[["Matriz"]]
lista[["dados_iris"]]

lista[[5]]

#Outras medidas de posição ainda funcionam para lista 
lista[[5]][2,2]
lista[["dados_iris"]]$Species



############################################## 
########### Parte 2: Funções #################
##############################################

# Basicamente todos os comandos do R e pacotes são funções, 
#algoritmos que processam atividades específicas, ex: 
#mean(), faz a soma de todos os valores e divide pelo número de observações 

#como fazer uma função? 

######################################
########### function(){} #############
######################################

#dentro dos parenteses: Variáveis
#dentro das chaves: a função a ser executada

#exemplo, uma equação de segundo grau 

#exemplo por resultado direto
f_teste <- function(x){
  x^2 + 3*x -2 
}

#resultado por return()
f_teste <- function(x){
  y = x^2 + 3*x -2 
  y^3 
  return(y)
}
#função que executa uma equação de segundo grau para qualquer valor de 'x' 
f_teste(2)
f_teste(3)
f_teste(1:10)

#fuções não precisam ser numéricas 

#ex: saber se um número é par 
f2 <- function(x){
  x%%2 == 0
}  

f2(2)
f2(5)
f2(50)

##############################################
########### Condições (if, else) #############
##############################################

#Estrutura if(){}
# if(TRUE){---} else{}

if(-1 < 0){ print("negativo")}

if(0 < 0){ print("negativo")}
if(2 < 0){ print("negativo")}
if(-4 < 0){ print("negativo")}

if(-4 < 0){ print("negativo")}else{print("positivo")}
if(2 < 0){ print("negativo")}else{print("positivo")}
if(1 < 0){ print("negativo")}else{print("positivo")}
if(0 < 0){ print("negativo")}else{print("positivo")}

#nested ifelse
if(0 < 0){ print("negativo")}else{
  if(0==0){print("Zero")}else{print("positive")}}

#Pode ser usado dentro de uma função!! 

f3 <- function(x) {
  if(x < 0){ print("negativo")}else{
    if(x==0){print("Zero")}else{ x^2}}
}
f3(10)
f3(0)
f3(-2)

### Essa Função não funciona para vetores
# a condição if else só observa um valor de cada vez 
f3(-3:3)

## condições "ou" | 

## condições "E" & 

############################################
########### Loops e Iterações  #############
############################################

## Dois principais comandos for() e while()

## for (variable in vector) { }

# Variável é um objeto em que os valores de um vetor serão substituídos.
# Exemplo: for(t in 1:10), repete uma função com valores de t de 1 a 10.
for(t in 1:10) {
  print(t)
}

#Vantagem: Loop com ambiente controlado e limitado 
#Desvantagem: é necessário saber os limites do objeto

# é possível colocar diversas funções em um loop 

f_teste <- function(x){
  y = x^2 + 3*x -2 
  
  return(y)
}

for( x in c(2,4,6,8,10)){
  print(f_teste(x))
}

#usando loops para salvar resultados
y<- array()

for(x in 1:10){
y[x] <- f_teste(x)
}

y


##### Live coding - Exemplo modelo de crescimento exponencial #####
### N_t+1 = N_t * r 
N = 3
r = 1.5 

for(t in 1:10){
  N[t+1] = N[t]*r
}

N
plot(N)


#### While loops #### 
# while "enquanto" (condição é verdadeira) {}
t =1
###### Condição ###### 
while (t <= 10) {
  #função a ser executada
  print(t)

  # Mudança no valor do objeto da condição 
  t = t+1
}

## Vantagens: Não precisa saber os limites do loop
## Desvantagem: vai rodar infinitamente se a condição nunca for alcançada 

# Para evitar loop infinito comando stop 
t = 1
iteracao = 1
while (t < 10) {
  print(t)
  
  #marcador de iterações
  iteracao = iteracao +1
  if(iteracao > 100){ stop("Loop Infinito")}
}


t = 1
iteracao = 1
while (t < 10) {
  print(t)
  
  t = t+1
  #marcador de iterações
  iteracao = iteracao +1
  if(iteracao > 100){ stop("Loop Infinito")}
}


# exemplo juntando um pouco de tudo

#cescimento exponencial 
#Quero saber quando a população for maior que 200

#população inicial/ Usando array para salvar outros valores no loop 
N <- array(3)
N
# Taxa de crescimento
r = 2 

#tempo inicial
t = 1 


#função crescimento exponencial

CE <- function(N) {
  #adiciona valores da função de crescimento
  y = N*r
  return(y)
}

CE(20)

#parada de segurança 
iteracao = 1

#condição: Maior valor populacional for menor que 200, continuar crescendo 
while (max(N) < 200) {
  #Função de crescimento
  N[t+1] <- CE(N[t])
  
  #adicionar passagem de tempo 
  t = t+1 
  print(t)

  #adicionar parada de segurança 
  iteracao = iteracao +1
  if(iteracao > 100){ stop("Loop Infinito")}
}

N

##################################
########### Pacotes  #############
##################################
#Por que pacotes?
# Adicionar novas funções
# Facilitar interface
# Otimizar processos

### Instalação ### 
install.packages("ggplot2")

#Instalação também pode ser feita pela aba de "Packages" 

# Só instalar não dá acesso ao pacote, é necessário carregá-lo na sessão 
install.packages("deSolve")

#para carregar: library() ou require()
library(deSolve)

require(deSolve)

#### R é uma linguagem #### e as vezes muito burro também 