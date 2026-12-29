# Grado y TC de abejas

base_datos <- readRDS("../00baseDatos/base_datos.RDS")
# especie <- base_datos$especies
# DIT <- base_datos$DIT 
# head(DIT)
# DIT$Abeja <- gsub(pattern = "_",replacement = ".",x = DIT$Abeja)
# DIT$ID <- NULL
# DIT <- unique(DIT)

DIT <- read.csv("../02salidas/DIT.baseDatos.csv")
head(DIT)

# Grados <- read.csv("../02salidas/Grados.csv")
# head(Grados)
# Grados_Abejas <- read.csv("../02salidas/Grados_Abejas.csv")
Grados_Abejas <- read.csv("../02salidas/GFE.csv")

# Grados_Abejas <- subset(Grados_Abejas, !is.nan(Z_Grado))

GyTC <- merge(Grados_Abejas, DIT, by="sp.armonizado", all.x = TRUE)
# GyTC_todas <- merge(Grados, DIT, by.x="especie", by.y="especies", all.x = TRUE)
# GyTC_todas_abejas <- subset(GyTC_todas, !is.na(Familia))

# table(is.na(GyTC_todas_abejas$DIT))

head(GyTC)
summary(GyTC$Z_Grado)
# GyTC <- subset(GyTC, !is.na(Z_Grado))

# head(GyTC_todas)
# table(GyTC_todas$Familia)
# head(Grados)


for(i in unique(GyTC$ID)){
  print(i)
  GyTC_i <- subset(GyTC, ID==i)
  png(filename = paste0("../03figuras/TCyGrado/dispersion_Grado_TC_",i,".png"))
  plot(Grado~DIT.final, data = GyTC_i, main=paste("DIT vs Grado \n matriz",i), las=1,
       ylab="Grado", 
       xlab="DIT (mm)",
       xlim=c(0,9),
       ylim=c(0,max(GyTC_i$Grado, na.rm = TRUE)*1.1))
  dev.off()
  
  png(filename = paste0("../03figuras/TCyGrado/dispersion_GradoRelativo_TC_",i,".png"))
  plot(Grado.relativo~DIT.final, data = GyTC_i, main=paste("DIT vs Grado relativo \n matriz",i), las=1,
       ylab="Grado relativo", 
       xlab="DIT (mm)",
       xlim=c(0,9),
       ylim=c(0,max(GyTC_i$Grado.relativo, na.rm = TRUE)*1.1))
  dev.off()
  
  # png(filename = paste0("../03figuras/TCyGrado/dispersion_Zscore_TC_",i,".png"))
  # plot(Z_Grado~DIT.final, data = GyTC_i, main=paste("DIT vs Z score \n matriz",i), las=1,
       # ylab="Z score", 
       # xlab="DIT (mm)",
       # xlim=c(0,9),
       # ylim=c(-1.5,max(GyTC_i$Z_Grado, na.rm = TRUE)*1.1))
  # dev.off()
  
}


# Global


par(mfrow=c(3,1))
# png(filename = paste0("../03figuras/TCyGrado_global/dispersion_Grado_TC_global.png"))
plot(Grado~DIT.final, data = GyTC, main="DIT vs Grado todas las matrices", las=1,
     ylab="Grado", 
     xlab="DIT (mm)",
     xlim=c(0,9),
     ylim=c(0,max(GyTC$Grado, na.rm = TRUE)*1.1))
# dev.off()

# png(filename = paste0("../03figuras/TCyGrado_global/dispersion_GradoRelativo_TC_global.png"))
plot(Grado.relativo~DIT.final, data = GyTC, main="DIT vs Grado relativo global", las=1,
     ylab="Grado relativo", 
     xlab="DIT (mm)",
     xlim=c(0,9),
     ylim=c(0,max(GyTC$Grado.relativo, na.rm = TRUE)*1.1))
# dev.off()

# png(filename = paste0("../03figuras/TCyGrado_global/dispersion_Zscore_TC_global.png"))
plot(Z_Grado~DIT.final, data = GyTC, main="DIT vs Z score global", las=1,
     ylab="Z score", 
     xlab="DIT (mm)",
     xlim=c(0,9),
     ylim=c(-1.5,max(GyTC$Z_Grado, na.rm = TRUE)*1.1))
# dev.off()
# 
library(psych)
pairs.panels(unique(GyTC[,c("Grado","Grado.relativo","Z_Grado","DIT.final")]))



write.csv(GyTC, file = "../02salidas/GyTCV2.csv", row.names = FALSE)


geo <- read.csv("../00baseDatos/tablas/ubicacion.geografica.csv")

m60 <- geo[geo$ID=="M_060",]
m60$ID <- "M_060.1"

m602 <- m60
m602$ID <- "M_060.2"


m61 <- geo[geo$ID=="M_061",]
m61$ID <- "M_061.1"

m612 <- m61
m612$ID <- "M_061.2"

m613 <- m61
m613$ID <- "M_061.3"

m614 <- m61
m614$ID <- "M_061.4"

m615 <- m61
m615$ID <- "M_061.5"

m616 <- m61
m616$ID <- "M_061.6"

m72 <- geo[geo$ID=="M_072",]
m72$ID <- "M_072.1"

m722 <- m72
m722$ID <- "M_072.2"

m723 <- m72
m723$ID <- "M_072.3"

m724 <- m72
m724$ID <- "M_072.4"

m725 <- m72
m725$ID <- "M_072.5"

m726 <- m72
m726$ID <- "M_072.6"

m727 <- m72
m727$ID <- "M_072.7"

m728 <- m72
m728$ID <- "M_072.8"

m729 <- m72
m729$ID <- "M_072.9"

m7210 <- m72
m7210$ID <- "M_072.10"

m7211 <- m72
m7211$ID <- "M_072.11"

m7212 <- m72
m7212$ID <- "M_072.12"

m79 <- geo[geo$ID=="M_079",]
m79$ID <- "M_079.1"

m792 <- m79
m792$ID <- "M_079.2"


geo <- rbind(geo, m60, m602, m61, m612, m613, m614, m615, m616,
             m72, m722, m723, m724, m725, m726, m727, m728, m729, m7210, m7211, m7212,
             m79, m792)

datos.analisis <- merge(geo, GyTC, by="ID", all.y=TRUE)
datos.analisis$Family <- NULL
datos.analisis <- unique(datos.analisis)
write.csv(datos.analisis, "../02salidas/datos.analisis.csv",row.names = FALSE)

datos.analisis.sin.nadit <- subset(datos.analisis, !is.na(DIT.final))
sort(unique(datos.analisis.sin.nadit$sp.armonizado))
