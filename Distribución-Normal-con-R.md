#####################################################
#Distribución normal
#####################################################


Función para graficar distribución normal

    normal_area <- function(mean = 0, sd = 1, lb, ub, acolor = "lightgray", ...) {
      x <- seq(mean - 3 * sd, mean + 3 * sd, length = 100) 
  
      if (missing(lb)) {
        lb <- min(x)
      }
      if (missing(ub)) {
        ub <- max(x)
      }
  
      x2 <- seq(lb, ub, length = 100)    
      plot(x, dnorm(x, mean, sd), type = "n", ylab = "")
  
      y <- dnorm(x2, mean, sd)
      polygon(c(lb, x2, ub), c(0, y, 0), col = acolor)
      lines(x, dnorm(x, mean, sd), type = "l", ...)
    }

###############################################
#Ejercicio
#############################################
El tiempo necesario para hacer un examen final en un determinado curso de una  universidad tiene una distribución normal cuya media es 80 minutos con desviación estándar de 10 minutos.

Conteste las siguientes preguntas:

a.¿Cuál es la probabilidad de terminar el examen en una hora o menos?
b.¿Cuál es la probabilidad de que un estudiante termine el examen en más de 60 minutos pero en menos de 75 minutos?

a.¿Cuál es la probabilidad de terminar el examen en una hora o menos?

Paso 1: Establecer parámetros

    miu<-80
    sigma<-10

Paso 2: Graficar la distribución
    normal_area(mean=miu, sd=sigma)

Paso 3: calcular probabilidad de terminar en menos de una hora

    prob<-round(pnorm(60,mean=miu,sd=sigma),2);prob#calcular probabilidad

#Paso 4: Graficar

    normal_area(mean = miu, sd = sigma, ub = 60, lwd = 2, acolor = "brown")

Parámetros de la función
mean: media de la variable normal
sd: desviación típica de la variable normal
lb: límite inferior del área
ub: límite superior del área
acolor: color del área

Gráfica final

    normal_area(mean = miu, sd = sigma, ub = 60, lwd = 2, acolor = "brown")
    text(55, 0.02,prob*100)#colocar texto en la gráfica

b.¿Cuál es la probabilidad de que un estudiante termine el examen en más de 60 minutos pero en menos de 75 minutos?

Paso 2: Graficar la distribución

    normal_area(mean=miu, sd=sigma)

Paso 3: calcular probabilidad de terminar en menos de una hora

    prob75<-pnorm(75,mean=miu,sd=sigma);prob75 #calcular probabilidad de terminar en 75
    prob60<-pnorm(60, mean=miu,sd=sigma);prob60 # Calcular probabilidad de terminar en 60

Restar
    
    prob60a75<-round(prob75 - prob60,4);prob60a75

Paso 4: Graficar

    normal_area(mean = miu, sd = sigma, ub = 60, lwd = 2, acolor = "brown")

Gráfica final

    normal_area(mean = miu, sd = sigma, lb= 60, ub = 75, lwd = 2, acolor = "brown")
    text(55, 0.02,prob60a75*100)#colocar texto en la gráfica