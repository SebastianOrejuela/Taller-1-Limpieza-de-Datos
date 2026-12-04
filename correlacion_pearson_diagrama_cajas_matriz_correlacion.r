# Cargar la base de datos
datos <- read.csv("Datos_limpios_cultivos_Valle.csv")

dim(datos)

names(datos)

str(datos)

# Seleccionar variables cuantitativas agrícolas
variables <- datos[, c("Ha_sembradas",
                       "Ha_cosechadas",
                       "Produccion_t",
                       "Rendimiento_t_ha")]

# Matriz de correlación de Pearson
correlacion <- cor(variables,
                   use = "pairwise.complete.obs",
                   method = "pearson")

correlacion

# Diagramas de dispersión
pairs(variables,
      main = "Relación entre variables agrícolas")

# Frecuencia de cada tipo de cultivo
table(datos$Tipo_cultivo)

as.data.frame(table(datos$Tipo_cultivo))

# Diagrama de cajas por tipo de cultivo
boxplot(Rendimiento_t_ha ~ Tipo_cultivo,
        data = datos,
        main = "Rendimiento según tipo de cultivo",
        xlab = "Tipo de cultivo",
        ylab = "Rendimiento (t/ha)",
        col = "lightblue",
        las = 2)
