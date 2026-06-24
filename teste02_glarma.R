# Modelos GLARMA, segundo teste IC

library(pacman)
p_load(glarma, rpart, rpart.plot)

# diretorio
caminho_dados <- "C:/Users/melga/OneDrive/Desktop/IC ANA JULIA/Data_CPDO.txt"

# base bruta
dados <- read.table(caminho_dados, header = TRUE)

#matriz variavel resposta
y_bronq <- dados$bronq_aguda


# criando um for para fazer todas as matrizes de variaveis explicativas
#(tem que ter intercepto - coluna de 1's) 
poluentes <- c("CO", "PM10", "NO", "NO2", "NOX", "O3")
lista_matrizes_x <- list()

for (poluente in poluentes) {
  x <- model.matrix(~ dados[[poluente]] + sen12 + cos12, data = dados)
  
  lista_matrizes_x[[poluente]] <- x
} 


###### CO (2,0,0)x(1,0,0) #####
modelo_co_ar1 <- glarma(y = y_bronq, 
                    X = lista_matrizes_x$CO, 
                    type = "Poi", 
                    method = "FS",          
                    residuals = "Pearson",  
                    phiLags = c(1,2,12))         

summary(modelo_co_ar1)
ts.plot(modelo_co_ar1$residuals)
acf(modelo_co_ar1$residuals)
pacf(modelo_co_ar1$residuals)


##### CO (2,0,0) ####
modelo_co_ar2 <- glarma(y = y_bronq, 
                        X = lista_matrizes_x$CO, 
                        type = "Poi", 
                        method = "FS",          
                        residuals = "Pearson",  
                        phiLags = c(1,2))         

summary(modelo_co_ar2)
plot(modelo_co_ar2$residuals)
acf(modelo_co_ar2$residuals)
pacf(modelo_co_ar2$residuals)

##### PM10 ####
modelo_pm10 <- glarma(y = y_bronq, 
                        X = lista_matrizes_x$PM10, 
                        type = "Poi", 
                        method = "FS",          
                        residuals = "Pearson",  
                        phiLags = c(1)) 
summary(modelo_pm10)
plot(modelo_pm10$residuals)
acf(modelo_pm10$residuals)
pacf(modelo_pm10$residuals)

plot(modelo_pm10)

##### NO #####
modelo_no <- glarma(y = y_bronq,
                    X = lista_matrizes_x$NO,
                    type = "Poi", 
                    method = "FS",          
                    residuals = "Pearson",  
                    phiLags = c(1)) 
summary(modelo_no)
plot(modelo_no$residuals)
acf(modelo_no$residuals)
pacf(modelo_no$residuals)

plot(modelo_no)

##### NO2 (2,0,0)x(1,0,0) #####
modelo_no2 <- glarma(y = y_bronq,
                    X = lista_matrizes_x$NO2,
                    type = "Poi", 
                    method = "FS",          
                    residuals = "Pearson",  
                    phiLags = c(1,2,12)) 
summary(modelo_no2)
plot(modelo_no2$residuals)
acf(modelo_no2$residuals)
pacf(modelo_no2$residuals)

##### NOX #####
modelo_nox <- glarma(y = y_bronq,
                     X = lista_matrizes_x$NOX,
                     type = "Poi", 
                     method = "FS",          
                     residuals = "Pearson",  
                     phiLags = c(1)) 
summary(modelo_nox)
plot(modelo_nox$residuals)
acf(modelo_nox$residuals)
pacf(modelo_nox$residuals)

##### O3 #####
modelo_o3 <- glarma(y = y_bronq,
                     X = lista_matrizes_x$O3,
                     type = "Poi", 
                     method = "FS",          
                     residuals = "Pearson",
                     phiLags = c(12),
                     thetaLags = c(1)) 
summary(modelo_o3)
plot(modelo_o3$residuals)
acf(modelo_o3$residuals)
pacf(modelo_o3$residuals)

##### TESTES MULTIVARIADO #####

x <- model.matrix(~ NOX + CO + sen12 + cos12 + sen6 + cos6,
                  data = dados)
#(2,0,0)x(0,1,1)
modelo_mult1 <- glarma(y = y_bronq,
                       X = x,
                       type = "Poi",
                       method = "FS",
                       residuals =  "Pearson",
                       phiLags = c(1,6))
                       #thetaLags = c(12)) 
summary(modelo_mult1)

plot(modelo_mult1$residuals)
acf(modelo_mult1$residuals)
pacf(modelo_mult1$residuals)


#################
arvore_bronq <- rpart(
  formula = bronq_aguda ~ CO + PM10 + NO + NO2 + NOX + O3,
  data = dados,
  method = "anova"
)

rpart.plot(arvore_bronq, 
           type = 3, 
           extra = 101, 
           main = "Variáveis Mais Importantes para Internações")
summary(arvore_bronq)
