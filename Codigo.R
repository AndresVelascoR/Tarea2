
# Universidad Del Valle - Facultad de ingenieria
#              Escuela de Estadística

#INTEGRANTES:
#Andres Felipe Velasco - 2517073
#Andrey Alirio Pinzon - 2518273
#Hanna Sofia Rivera - 2516387

###Librerias
library(ggplot2)
####PUNTO 1####


# a) Construir la matriz de calificaciones

# Filas = estudiantes
# Columnas = asignaturas

Calificaciones <- matrix(c(
  7.0, 6.5, 9.2,
  7.5, 9.4, 7.3,
  7.6, 9.2, 8.0,
  5.0, 6.5, 6.5,
  6.0, 6.0, 7.8,
  7.8, 9.6, 7.7,
  6.3, 6.4, 8.2,
  7.9, 9.7, 7.5,
  6.0, 6.0, 6.5,
  6.8, 7.2, 8.7
), nrow = 10, byrow = TRUE)

# Asignar nombres a columnas
colnames(Calificaciones) <- c("Matemáticas", "Ciencias", "Español")

# Asignar nombres a filas
rownames(Calificaciones) <- c("Lucía","Pedro", "Carmen",
                              "Luis", "Andrés", "Ana", "Carlos",
                              "José", "Sonia", "María")

# Mostrar matriz
Calificaciones

### b) Estadísticas descriptivas ###

# Resumen estadístico
summary(Calificaciones)

# Media por asignatura
colMeans(Calificaciones)

# Desviación estándar por asignatura
apply(Calificaciones, 2, sd)

# Varianza por asignatura
apply(Calificaciones, 2, var)



### c) Calificación promedio por estudiante ###

promedio_estudiante <- rowMeans(Calificaciones)

promedio_estudiante



### d) Persona con calificación máxima
#    en Matemáticas ###

max_mate <- which.max(Calificaciones[,1])

nombre_est<- rownames(Calificaciones)[max_mate]

nota <- Calificaciones[max_mate, "Matemáticas"]

mj_nota <- paste("El estudiante con mejor nota en matematicas fue",nombre_est, "con una nota de", nota )
mj_nota


### e) Persona con calificación mínima
#    en Español


min_esp <- which(Calificaciones[,3]== min(Calificaciones[,3]))

nombre_est2<- rownames(Calificaciones)[min_esp]

nota2 <- min(Calificaciones[,3])

mn_nota <- paste("Los estudiantes con menor nota en Español fueron",
                 paste(nombre_est2, collapse = " y "),
                 "con una nota de",
                 nota2 )
mn_nota

# f) Diagrama de cajas

boxplot(Calificaciones,
        main = "Diagrama de cajas",
        col = c("lightblue", "lightgreen", "lightpink"),
        xlab = "Materias", 
        ylab = "Calificaciones" )
prom <- colMeans(Calificaciones)

# Puntos del promedio
points(1:3, prom,
       col = "black",
       pch = 19)

# Mostrar valores
text(1:3, prom,
     labels = round(prom,2),
     pos = 3,
     col = "black")
desv <- apply(Calificaciones, 2, sd)

materia <- names(which.max(desv))

valor <- max(desv)

paste("La asignatura con mayor variabilidad es",
  materia,
  "con una desviacion estandar de",
  round(valor,2)
)
# TAMBIEN PODEMOS USAR LA VARIANZA Y NOS DA EL MISMO RESULTADO 
varianza <- apply(Calificaciones, 2, var)

materia1 <- names(which.max(desv))

valor1 <- max(desv)

paste("La asignatura con mayor variabilidad es",
      materia1,
      "con una varianza de",
      round(valor1,2)
)
# La asignatura con mayor varianza
# será la de mayor variabilidad



#### PUNTO 2 ####


# Y = Ciencias
Y <- matrix(c(
  6.5,
  9.4,
  9.2,
  6.5,
  6.0,
  9.6,
  6.4,
  9.7,
  6.0,
  7.2
), ncol = 1)

Y


# Construcción de la matriz X
# Primera columna = unos
# Segunda columna = Matemáticas


X <- matrix(c(
  1, 7.0,
  1, 7.5,
  1, 7.6,
  1, 5.0,
  1, 6.0,
  1, 7.8,
  1, 6.3,
  1, 7.9,
  1, 6.0,
  1, 6.8
), ncol = 2, byrow = TRUE)

X

# Cálculo de B
# B = (X'X)^(-1) X'Y

### Tengamos en cuenta las propiedades vistas en clase para matrices
#A %*% B - Multiplicacion de dos matrices
#t(A) ## transpuesta de la matrix
#solve(A) ## inversa de la matrix
#eigen(A) ## valores y vectores propios
#dim(A) ## dimension de una matriz

B <- solve(t(X) %*% X) %*% t(X) %*% Y

B
# Mostrar coeficientes
intercepto <- B[1,1] #b0
pendiente <- B[2,1] #b1

intercepto
pendiente

#### PUNTO 3 ####

#Definimos la funcion para graficar variables

graf_variables <- function(datos){
  
  # Recorrer todas las columnas
  for(i in 1:ncol(datos)){
    # Guardar la columna actual
    variable <- datos[, i]
    # Guardar el nombre de la columna
    nombre <- names(datos)[i]
    
    # Verificar si la variable es numerica
    if(is.numeric(variable)){
      
      # Crear histograma
      hist(variable,
           main = paste("Histograma de", nombre),
           xlab = nombre,
           ylab = "Frecuencia",
           col = "lightblue",
           border = "black")
      
    } else {
      
      # Crear diagrama de barras
      barplot(table(variable),
              main = paste("Diagrama de barras de", nombre),
              xlab = nombre,
              ylab = "Frecuencia",
              col = "lightgreen")
      
    }
    
  }
  
}

graf_variables(iris)

#### PUNTO 4 ####
# -----PUNTO 4.1-----
# ¿Qué significa el símbolo ">" en la consola?

# a. Que va asignar un objeto
# Falso, ">" no sirve para asignar objetos

# b. Que va crear un objeto
# Falso, ">" no crea objetos

# c. Que va iniciar una instrucción
# Verdadero, ">" indica que R está listo para recibir instrucciones

2 + 3

# d. Que no puede iniciar una instrucción
# Falso, Sí permite iniciar instrucciones


# -----PUNTO 4.2-----
# ¿Cómo se pueden asignar objetos?

# a. Usando el comando ">"
# Falso, ">" solo indica que la consola está lista

# b. Usando el comando "+"
# Falso, "+" sirve para sumar

# c. Usando el comando "="
# Verdadero, "=" permite asignar valores

x = 10
x

# d. Usando el comando "<-" o "->"
# Verdadero, Son operadores de asignación en R

y <- 20
y

30 -> z
z


# -----PUNTO 4.3-----
# Extraer valores mayores o iguales a 21

x <- c(10,20,21,22,24)

# a. x[x>21]
# Falso, No incluye el 21

x[x > 21]

# b. x{>21}
# Falso, La sintaxis es incorrecta

# c. x{x=>21}
# Falso, "=>" no existe en R

# d. x[x>=21]
# Verdadero, Extrae valores mayores o iguales a 21

x[x >= 21]


# -----PUNTO 4.4-----
# Máximo de la columna 1


ww <- matrix(c(x,c(15,12,30,21,14)),5,2)

ww

# a. ww[ww==max(ww)]
# Falso, Busca el máximo de toda la matriz

ww[ww == max(ww)]

# b. ww[ww==max(ww[1,])]
# Falso, Busca el máximo de la fila 1

ww[ww == max(ww[1,])]

# c. ww[ww==max(ww[,1])]
# Parcialmente Correcto, Busca el máximo de la columna 1, pero luego lo compara 
# con toda la matrix y arroja todos los valores iguales y no solo los de la columna 1 

ww[ww == max(ww[,1])]

# d. max(ww[,1])
# Verdadero, Obtiene directamente el máximo de la columna 1

max(ww[,1])


# -----PUNTO 4.5-----
# Multiplicar matrices para obtener una matriz 2x2

zz <- matrix(1:10,5,2)

# a. ww %*% zz
# Falso, Las dimensiones no coinciden

# b. ww * zz
# Falso, "*" multiplica elemento a elemento

ww * zz

# c. t(ww) %*% zz
# Verdadero, Produce una matriz 2x2

t(ww) %*% zz

# d. ww %*% t(zz)
# Falso, Produce una matriz 5x5

ww %*% t(zz)


