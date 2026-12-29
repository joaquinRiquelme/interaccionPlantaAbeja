library(ordinal)
library(tidyverse)
library(ggeffects)

set.seed(123)

datos_insectos <- read.csv("../02salidas/datos.analisis.categorizado.csv")
datos_insectos <- subset(datos_insectos, !is.na(DIT.final))
head(datos_insectos)
summary(datos_insectos)

# Categorias en funcion del cuantil de Z_Grado 
datos_insectos$clase_especializacion2 <- ntile(datos_insectos$Z_Grado, n=2)
datos_insectos$clase_especializacion3 <- ntile(datos_insectos$Z_Grado, n=3)
datos_insectos$clase_especializacion4 <- ntile(datos_insectos$Z_Grado, n=4)
datos_insectos$clase_especializacion5 <- ntile(datos_insectos$Z_Grado, n=5)
datos_insectos$clase_especializacion6 <- ntile(datos_insectos$Z_Grado, n=6)
datos_insectos$clase_especializacion7 <- ntile(datos_insectos$Z_Grado, n=7)
datos_insectos$clase_especializacion8 <- ntile(datos_insectos$Z_Grado, n=8)



# 1. Crear datos simulados de ejealias()# 1. Crear datos simulados de ejemplo
datos_ajuste<- unique(data.frame(
  ID = factor(datos_insectos$ID),
  DIT = datos_insectos$DIT.final,
  Esp= datos_insectos$sp.armonizado,
  Z_Grado = datos_insectos$Z_Grado,
  GGT2 = factor(datos_insectos$clase_especializacion2),
  GGT3 = factor(datos_insectos$clase_especializacion3),
  GGT4 = factor(datos_insectos$clase_especializacion4),
  GGT5 = factor(datos_insectos$clase_especializacion5),
  GGT6 = factor(datos_insectos$clase_especializacion6),
  GGT7 = factor(datos_insectos$clase_especializacion7),
  GGT8 = factor(datos_insectos$clase_especializacion8)))



datos_ajuste2 <- unique(datos_ajuste[,c("DIT","Esp")])
png("../03figuras/EstadisticaDescriptiva/Distribucion_DIT.png")
par(mfrow=c(2,1))
boxplot(datos_ajuste2$DIT,  main="", horizontal = TRUE, ylim=c(0,9),xlab="", frame=FALSE)
# abline(v=median(datos_ajuste2$DIT), col="red",lty=2,lwd=2)
hist(datos_ajuste2$DIT, xlim=c(0,9), xlab="Intertegular distance (mm)", las=1, main="", ylim=c(0,110))
abline(v=median(datos_ajuste2$DIT), col="red",lty=2,lwd=2)
text(x=median(datos_ajuste2$DIT)*1.55, y=100, labels = paste("Median =", round(median(datos_ajuste2$DIT),2)))
dev.off()

sink("../02salidas/Est_DIT.txt")
cat(paste("n =", nrow(datos_ajuste2)),"\n")
summary(datos_ajuste2$DIT)
sink()

png("../03figuras/EstadisticaDescriptiva/Distribucion_Z_Grado.png")
par(mfrow=c(2,1))
boxplot(datos_ajuste$Z_Grado, horizontal = TRUE, ylim=c(-2,11),xlab="",main="", frame=FALSE)
hist(datos_ajuste$Z_Grado, xlim=c(-2,11),las=1, xlab="Standardized degree (z-degree)",main="")
abline(v=median(datos_ajuste$Z_Grado, na.rm=TRUE), col="red",lty=2,lwd=2)
text(x=1.55, y=390, labels = paste("Median =", round(median(datos_ajuste$Z_Grado, na.rm = TRUE),2)))
dev.off()

sink("../02salidas/Est_Z_Grado.txt")
cat(paste("n =", sum(!is.na(datos_ajuste$Z_Grado)),"\n"))
summary(datos_ajuste$Z_Grado)
sink()


head(datos_ajuste)
summary(datos_ajuste)

# 2. Ajustar el modelo ordinal mixto
# Evaluamos el efecto del Tratamiento (fijo) controlando por Paciente (aleatorio)
modelo_abejas2 <- clmm(GGT2 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas3 <- clmm(GGT3 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas4 <- clmm(GGT4 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas5 <- clmm(GGT5 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas6 <- clmm(GGT6 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas7 <- clmm(GGT7 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)
modelo_abejas8 <- clmm(GGT8 ~ DIT + (1 | ID) +  (1 | Esp), data = datos_ajuste)

# 3. Ver los resultados del modelo
print(summary(modelo_abejas2))

sink("../02salidas/resultadosOrdinalMixto2.txt")
summary(modelo_abejas2)
tabla_coef2 <- coef(summary(modelo_abejas2))
print(tabla_coef2)
sink()

sink("../02salidas/resultadosOrdinalMixto3.txt")
summary(modelo_abejas3)
tabla_coef3 <- coef(summary(modelo_abejas3))
print(tabla_coef3)
sink()

sink("../02salidas/resultadosOrdinalMixto4.txt")
summary(modelo_abejas4)
tabla_coef4 <- coef(summary(modelo_abejas4))
print(tabla_coef4)
sink()


sink("../02salidas/resultadosOrdinalMixto5.txt")
summary(modelo_abejas5)
tabla_coef5 <- coef(summary(modelo_abejas5))
print(tabla_coef5)
sink()

sink("../02salidas/resultadosOrdinalMixto6.txt")
summary(modelo_abejas6)
tabla_coef6 <- coef(summary(modelo_abejas6))
print(tabla_coef6)
sink()

sink("../02salidas/resultadosOrdinalMixto7.txt")
summary(modelo_abejas7)
tabla_coef7 <- coef(summary(modelo_abejas7))
print(tabla_coef7)
sink()

sink("../02salidas/resultadosOrdinalMixto8.txt")
summary(modelo_abejas8)
tabla_coef8 <- coef(summary(modelo_abejas8))
print(tabla_coef8)
sink()



# Predicciones marginales en función de la cobertura y el tipo de manejo
# Averages over all factor levels of ID and Esp instead of fixing to M_001 / Apis mellifera
pred_prob2 <- ggpredict(
  modelo_abejas2, 
  terms = "DIT [all]", 
  margin = "marginalmeans")

pred_prob3 <- ggpredict(
  modelo_abejas3, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob4 <- ggpredict(
  modelo_abejas4, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob5 <- ggpredict(
  modelo_abejas5, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob6 <- ggpredict(
  modelo_abejas6, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob7 <- ggpredict(
  modelo_abejas7, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob8 <- ggpredict(
  modelo_abejas8, 
  terms = c("DIT [all]"), 
  margin = "marginalmeans"
)

pred_prob2


etiquetas_leyenda <- c(
  "1" = "Specialist",
  "2" = "Generalist"
)
# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p2 <- ggplot(pred_prob2,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  # facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Degree of trophic generalization", option = "D", labels=etiquetas_leyenda) +
  scale_fill_viridis_d(name = "Degree of trophic generalization", option = "D", labels=etiquetas_leyenda) +
  labs(
    # title = "Comportamiento del Modelo Logístico Ordinal",
    title = "",
    # subtitle = "Probabilidad predicha de cada categoría de GGT",
    subtitle = "",
    x = "Intertegular distance (mm)",
    y = "Predicted probability"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")

p2
ggsave(
  "../03figuras/AnalisisGradoDIT/OrdinalMixto2.png",
  plot = p2,
  device = ragg::agg_png, # or omit device; dpi = 300 is good for print
  width = 16,
  height = 12,
  units = "cm",
  dpi = 300
)



# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p3 <- ggplot(pred_prob3,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  scale_fill_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  labs(
    title = "Comportamiento del Modelo Logístico Ordinal",
    subtitle = "Probabilidad predicha de cada categoría de GGT",
    x = "DIT (mm)",
    y = "Probabilidad predicha"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")


ggsave("../03figuras/AnalisisGradoDIT/OrdinalMixto3.eps",
       plot = p3,
       device = cairo_ps,
       width = 16,
       height = 12,
       units = "cm")

# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p4 <- ggplot(pred_prob4,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  scale_fill_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  labs(
    title = "Comportamiento del Modelo Logístico Ordinal",
    subtitle = "Probabilidad predicha de cada categoría de GGT",
    x = "DIT (mm)",
    y = "Probabilidad predicha"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")

p4
ggsave("../03figuras/AnalisisGradoDIT/OrdinalMixto4.eps",
       plot = p4,
       device = cairo_ps,
       width = 16,
       height = 12,
       units = "cm")

# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p5 <- ggplot(pred_prob5,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  # facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Degree of trophic generalization", option = "D") +
  scale_fill_viridis_d(name = "Degree of trophic generalization", option = "D") +
  labs(
    # title = "Comportamiento del Modelo Logístico Ordinal",
    title = "",
    # subtitle = "Probabilidad predicha de cada categoría de GGT",
    subtitle = "",
    x = "Intertegular distance (mm)",
    y = "Predicted probability")+
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")

p5
ggsave(
  "../03figuras/AnalisisGradoDIT/OrdinalMixto5.png",
  plot = p5,
  device = ragg::agg_png, # or omit device; dpi = 300 is good for print
  width = 16,
  height = 12,
  units = "cm",
  dpi = 300
)

# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p6 <- ggplot(pred_prob6,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  scale_fill_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  labs(
    title = "Comportamiento del Modelo Logístico Ordinal",
    subtitle = "Probabilidad predicha de cada categoría de GGT",
    x = "DIT (mm)",
    y = "Probabilidad predicha"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")


ggsave("../03figuras/AnalisisGradoDIT/OrdinalMixto6.eps",
       plot = p6,
       device = cairo_ps,
       width = 16,
       height = 12,
       units = "cm")
# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p7 <- ggplot(pred_prob7,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  # facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Degree of trophic generalization", option = "D") +
  scale_fill_viridis_d(name = "Degree of trophic generalization", option = "D") +
  labs(
    # title = "Comportamiento del Modelo Logístico Ordinal",
    title = "",
    # subtitle = "Probabilidad predicha de cada categoría de GGT",
    subtitle = "",
    x = "Intertegular distance (mm)",
    y = "Predicted probability")+
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")

p7
ggsave(
  "../03figuras/AnalisisGradoDIT/OrdinalMixto7.png",
  plot = p7,
  device = ragg::agg_png, # or omit device; dpi = 300 is good for print
  width = 16,
  height = 12,
  units = "cm",
  dpi = 300
)


# Gráfico de líneas por nivel de respuesta (Categoría Ordinal)
p8 <- ggplot(pred_prob8,aes(x = x, y = predicted, color = response.level)) +
  geom_line(linewidth = 1.1) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high, fill = response.level),
    alpha = 0.15, 
    color = NA
  ) +
  facet_wrap(~ group) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  scale_fill_viridis_d(name = "Categoría de generalización trófica", option = "D") +
  labs(
    title = "Comportamiento del Modelo Logístico Ordinal",
    subtitle = "Probabilidad predicha de cada categoría de GGT",
    x = "DIT (mm)",
    y = "Probabilidad predicha"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", strip.face = "bold")


ggsave("../03figuras/AnalisisGradoDIT/OrdinalMixto8.eps",
       plot = p8,
       device = cairo_ps,
       width = 16,
       height = 12,
       units = "cm")

