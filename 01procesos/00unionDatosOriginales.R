# Compilacion de datos originales de interaccion planta-polinizador
library("tidyverse")
library("writexl")
library("taxize")

base_datos <- readRDS("../00baseDatos/base_datos.RDS")

# Matriz general
matriz.general <-  readxl::read_excel("../00baseDatos/Matriz_general.xlsx", sheet = 1, skip = 1)[,-1]
fuentes <- unique(matriz.general$ID)
fuentes[fuentes=="Santos_2010"] <- "M_076"
fuentes <- substr(x = fuentes, start = regexpr(pattern = "_", text = fuentes)+1,  stop = nchar(fuentes))
fuentes[fuentes=="Kahe"] <- "074"
fuentes[fuentes=="kbcontrol2009"] <- "075.1"
fuentes[fuentes=="kbrest2009"] <- "075.2"
fuentes[fuentes=="Var2012"] <- "077"
fuentes[fuentes=="11.1"] <- "011.1"
fuentes[fuentes=="11.2"] <- "011.2"
fuentes<-fuentes[fuentes!="078"]
fuentes[fuentes=="chaco0611"] <- "079"
fuentes[fuentes=="res_1521"] <- "080"
fuentes <- fuentes[fuentes!=""]
fuentes <- c(fuentes,c("072.1", "072.2", "072.3",
                       "072.4", "072.5", "072.6",
                       "072.7", "072.8", "072.9",
                       "072.10", "072.11", "072.12"))
fuentes <- fuentes[fuentes!="072"]


fuentes.carpetas <- list.files(path = "../00baseDatos/datosOriginales/")
fuentes.carpetas.id <- substr(fuentes.carpetas, 1, regexpr(pattern = "_", text = fuentes.carpetas)-1)

# fuentes que estan en la martriz pero no en las carpetas
setdiff(fuentes, fuentes.carpetas.id)
setdiff(fuentes.carpetas.id,fuentes)

# fuentes que estan en las carpetas pero no en la martriz 
setdiff(fuentes.carpetas.id, fuentes)

for(fuentes.i in fuentes){
  file.fuente <- list.files("../00baseDatos/datosOriginales/")[
    grep(pattern = paste0(fuentes.i, "_"), 
         substr(x = list.files("../00baseDatos/datosOriginales/"), 1,7))]
  print(file.fuente)
  
  archivos <- list.files(paste("../00baseDatos/datosOriginales/",file.fuente,sep=""))
  
  archivos.csv <- archivos[grep(pattern = ".csv", x = archivos)]
  if(length(grep(pattern = "specie", x = archivos.csv)) > 0 ){
    archivos.csv <- archivos.csv[-grep(pattern = "specie", x = archivos.csv)]}
  archivo.csv.i <- archivos.csv[grep(pattern = fuentes.i, x = archivos.csv)]
  
  matriz.i <- read.csv(file.path("../00baseDatos/datosOriginales/",file.fuente,archivo.csv.i))
  matriz.i2 <- read.csv2(file.path("../00baseDatos/datosOriginales/",file.fuente,archivo.csv.i))
  
  if(ncol(matriz.i)>1){matriz.ancha.i <- matriz.i}
  if(ncol(matriz.i)==1){matriz.ancha.i <- matriz.i2}
  
  names(matriz.ancha.i)[1] <- "plantas"
  matriz.ancha.i$plantas <- gsub(pattern = " ", replacement = ".", x = matriz.ancha.i$plantas) 
  matriz.ancha.i$plantas <- gsub(pattern = "_", replacement = ".", x = matriz.ancha.i$plantas) 
  
  nombres.nuevos <- names(matriz.ancha.i)
  nombres.nuevos <- gsub(pattern = " ", replacement = ".", x = nombres.nuevos)
  nombres.nuevos <- gsub(pattern = "_", replacement = ".", x = nombres.nuevos)
  
  for(nombre.i in nombres.nuevos){
    if(substr(nombre.i, nchar(nombre.i), nchar(nombre.i))=="."){
      nombres.nuevos[nombres.nuevos==nombre.i] <- substr(nombre.i, 1, nchar(nombre.i)-1)
    }
  }
  
  names(matriz.ancha.i) <- nombres.nuevos
  
  base_datos[[paste("matriz_ancha",fuentes.i,sep=".")]] <- matriz.ancha.i
  write.csv(matriz.ancha.i, file = paste("../00baseDatos/tablas/matriz_ancha",fuentes.i,"csv",sep="."), row.names = FALSE)
  
  matriz.ancha.i <- cbind(ID = paste("M", fuentes.i, sep="_"), matriz.ancha.i)
  
  matriz.larga.i <- data.frame(
    matriz.ancha.i |> 
      group_by(ID, plantas) |> 
      pivot_longer(cols = names(matriz.ancha.i)[3:ncol(matriz.ancha.i)],
                   values_to = "interaccion",
                   names_to = "especie"))
  
  base_datos[[paste("matriz_larga", fuentes.i,sep=".")]] <- matriz.larga.i
  write.csv(matriz.larga.i, file = paste("../00baseDatos/tablas/matriz_larga",fuentes.i,"csv",sep="."), row.names = FALSE)
  
  # if(isTRUE(file.fuente)){
  # files.csv <- grep(pattern = ".csv",
  # x = list.files(paste("datosOriginales/",file.fuente,sep="")))
  # }
  
}

head(base_datos$matriz_ancha.001)
head(base_datos$matriz_larga.001)


# creacion de una sola matriz en formato largo con todas las fuentes de datos
matrices.largas <- list.files(path = "../00baseDatos/tablas/", pattern = "matriz_larga")

matriz_comp_larga <- c()
for(m.i in matrices.largas){
  print(m.i)
  matriz_comp_larga <- rbind(matriz_comp_larga, read.csv(file = file.path("../00baseDatos/tablas",m.i)))
}

head(matriz_comp_larga)
unique(matriz_comp_larga$ID)
table(matriz_comp_larga$ID)
length(unique(matriz_comp_larga$plantas))
length(unique(matriz_comp_larga$especie))
hist(log(log(matriz_comp_larga$interaccion)))


base_datos$matriz_comp_larga <- matriz_comp_larga

# redes temporales faltantes ----
ml.arm <- matriz_comp_larga
summary(ml.arm$interaccion)
ml.arm <- subset(ml.arm, interaccion!=0)
ml.arm <- subset(ml.arm, !is.na(interaccion))
head(ml.arm)

## Matriz 60 se debe separar en 60A 1-12 y 60B 13-24 desde las redes temporales ----
print("Inicio Kaiser060A")
RT.Kaise60 <- list.files(path="../00baseDatos/redestemproalesidactualizadomatricescuantitativass/M_PL_060_KBunbury_temporales/",
                         pattern = ".csv", full.names = TRUE)

RT.Kaise60 <- RT.Kaise60[!(RT.Kaise60 %in% grepv(pattern = "species", x = RT.Kaise60))]
kaiser60.l <- c()

for(i in RT.Kaise60){
  kaiser60.i <- read.csv(i)
  print(dim(kaiser60.i))
  kaiser60.i.l <- pivot_longer(kaiser60.i, cols = 2:ncol(kaiser60.i))
  kaiser60.i.t <- substr(i, nchar(i)-5, nchar(i)-4)
  kaiser60.i.l$t <- kaiser60.i.t
  kaiser60.l <- rbind(kaiser60.l,kaiser60.i.l)
  
}

head(kaiser60.l)
kaiser60 <- subset(kaiser60.l, value!=0)
kaiser60$plantas <- kaiser60$X
kaiser60$especie <- kaiser60$name
kaiser60$interaccion <- kaiser60$value
head(kaiser60)
head(ml.arm)

kaiser60.1 <- subset(kaiser60, t <= 12)
kaiser60.1$ID <- "M_060.1"

kaiser60.2 <- subset(kaiser60, t >= 13)
kaiser60.2$ID <- "M_060.2"

head(kaiser60.1)
head(kaiser60.2)

kaiser60.12 <- rbind(kaiser60.1, kaiser60.2)
kaiser60.12 <- kaiser60.12[,c("ID","plantas","especie","interaccion")]
ml.arm <- subset(ml.arm, ID!="M_060")
ml.arm <- rbind(ml.arm, kaiser60.12)


## Proyecto 61 Kaiser Bunbury ----
print("Inicio Kaiser061")
RT.Kaise61 <- list.files(path="../00baseDatos/redestemproalesidactualizadomatricescuantitativass/M_PL_061_KBunbury_2014_Temporales",
                         pattern = ".csv", full.names = TRUE)

kaiser61.l <- c()

for(i in RT.Kaise61){
  kaiser61.i <- read.csv(i)
  print(dim(kaiser61.i))
  kaiser61.i.l <- pivot_longer(kaiser61.i, cols = 2:ncol(kaiser61.i))
  kaiser61.i.t <- substr(i, nchar(i)-5, nchar(i)-4)
  kaiser61.i.l$t <- kaiser61.i.t
  kaiser61.l <- rbind(kaiser61.l, kaiser61.i.l)
  
}

head(kaiser61.l)
kaiser61 <- subset(kaiser61.l, value!=0)
names(kaiser61) <- c("plant_code","pol_code","value","t")
kaiser61$especie <- gsub(pattern = "\\.$", replacement = "", x = kaiser61$pol_code)
kaiser61$especie <- gsub(pattern = "[.]", replacement = "_", x = kaiser61$especie)
kaiser61$plantas <- kaiser61$plant_code
kaiser61$interaccion <- kaiser61$value

kaiser61$t <- as.numeric(kaiser61$t)
kaiser61.1 <- subset(kaiser61, t <= 8)
kaiser61.1$ID <- "M_061.1"

kaiser61.2 <- subset(kaiser61, t > 8 & t <= 16)
kaiser61.2$ID <- "M_061.2"

kaiser61.3 <- subset(kaiser61, t > 16  & t <= 24)
kaiser61.3$ID <- "M_061.3"

kaiser61.4 <- subset(kaiser61, t > 24  & t <= 32)
kaiser61.4$ID <- "M_061.4"

kaiser61.5 <- subset(kaiser61, t >  32 & t <= 40)
kaiser61.5$ID <- "M_061.5"

kaiser61.6 <- subset(kaiser61, t >  40 & t <= 48)
kaiser61.6$ID <- "M_061.6"

kaiser.61.all <- rbind(kaiser61.1, kaiser61.2, kaiser61.3, kaiser61.4, kaiser61.5, kaiser61.6)
kaiser.61.all <- kaiser.61.all[,c("ID","plantas","especie","interaccion")]
head(kaiser.61.all)

ml.arm <- subset(ml.arm, ID!="M_061")
ml.arm <- rbind(ml.arm, kaiser.61.all)


## 79 Chacoff separar en 79.1 2006 y 79.2 2007-2011 ----
print("Inicio Chachoff 079")
RT.chachoff <- list.files(path="../00baseDatos/redestemproalesidactualizadomatricescuantitativass/79_1chacoff_2006 - redes temporales/",
                          pattern = ".xlsx", full.names = TRUE)
chacof.l <- c()

for(i in RT.chachoff){
  chacof.i <- readxl::read_excel(i)
  print(dim(chacof.i))
  chacof.i.l <- pivot_longer(chacof.i, cols = 2:136)
  chacof.i.anho <- substr(i, nchar(i)-8, nchar(i)-5)
  chacof.i.l$anho <- chacof.i.anho
  chacof.l <- rbind(chacof.l,chacof.i.l)
  
}

head(chacof.l)
chacof <- subset(chacof.l, value!=0)
chacof$anho <- as.numeric(chacof$anho)

names(chacof) <- c("plant_code","pol_code","value","anho")
plantas <- read.csv("../00baseDatos/redestemproalesidactualizadomatricescuantitativass/79_1chacoff_2006 - redes temporales/11794503.v4 (Interacciones planta-polinizador (visitas a flores)/plant_names.csv")
insectos <- read.csv("../00baseDatos/redestemproalesidactualizadomatricescuantitativass/79_1chacoff_2006 - redes temporales/11794503.v4 (Interacciones planta-polinizador (visitas a flores)/insect_names.csv")

chacof.p <- merge(chacof, plantas, by="plant_code")
chacof.f <- merge(chacof.p, insectos, by="pol_code", suffixes = c("_plant","_pol"))



chacof.f$especie <- chacof.f$species_name_pol
chacof.f$plantas <- chacof.f$species_name_plant
chacof.f$interaccion <- chacof.f$value


chacof.1 <- subset(chacof.f, anho==2006)
chacof.1$ID <- "M_079.1"

# Importante exlucion de año 2006 por diferencias metodologicas
chacof.2 <- subset(chacof.f, anho>2006)
chacof.2$ID <- "M_079.2"

chacof.all <- rbind(chacof.1, chacof.2)

head(chacof.all)
chacof.all <- chacof.all[,c("ID","plantas","especie","interaccion")]

ml.arm <- subset(ml.arm, ID!="M_079")
ml.arm <- rbind(ml.arm, chacof.all)


ml.arm$plantas[ml.arm$plantas=="Argyranthemum.frutescencs"] <- "Argyranthemum.frutescens" 
ml.arm$plantas[ml.arm$plantas=="Ampetopsis.brevipedunculata"] <- "Ampelopsis.brevipedunculata" 
# ml.arm$plantas[ml.arm$plantas=="AB"] <- "Acacia.bahiensis" 

## codigos de matriz 076 ----
codigos076 <- read.csv("../00baseDatos/datosOriginales/076_Santos _2010/Anexo1_codigos_plantas.csv")

codigos076$genero <- 
  substr(codigos076$Plant.species.visited, 
         start = 1, 
         stop = regexpr(pattern = "[ ]", text = codigos076$Plant.species.visited)-1)

codigos076$especie.full <- 
  substr(codigos076$Plant.species.visited, 
         start = regexpr(pattern = "[ ]", text = codigos076$Plant.species.visited)+1, 
         stop = nchar(codigos076$Plant.species.visited))

codigos076$epiteto <- 
  substr(gsub(x = codigos076$especie.full, pattern = "[().&]",replacement = ""), 
         start = 1,
         stop = regexpr(pattern = "[ ]", text = codigos076$especie.full)-1)

codigos076$epiteto[codigos076$epiteto=="aﬀ "] <- "globosa"
codigos076$epiteto[codigos076$epiteto==""] <- "sp"

codigos076$genero.especie <- paste(codigos076$genero, codigos076$epiteto, sep=".")
codigos076 <- codigos076[,c("Plant.species.codes","genero.especie")]
codigos076 <- rbind(codigos076, data.frame(Plant.species.codes="AS", 
                                           genero.especie="Unidentified.076.sp1"))
codigos076 <- rbind(codigos076, data.frame(Plant.species.codes="SG2", 
                                           genero.especie="Unidentified.076.sp2"))

ml.arm.sin76 <- subset(ml.arm, ID!="M_076")
ml.arm.76 <- subset(ml.arm, ID=="M_076")

m76 <- merge(ml.arm.76, codigos076, by.x="plantas", by.y = "Plant.species.codes", all.x = TRUE)
m76$plantas <- m76$genero.especie
m76 <- m76[,c("ID","plantas","especie","interaccion")]

# separar matriz 72.


ml.arm <- rbind(ml.arm.sin76, m76)



head(ml.arm)

ml.arm <- subset(ml.arm, ID != "M_072")
ml.arm <- subset(ml.arm, ID != "M_075.1")
ml.arm <- subset(ml.arm, ID != "M_075.2")

table(ml.arm$ID)
unique(ml.arm$ID)

boxplot(log(ml.arm$interaccion))
matriz_comp_larga <- ml.arm

write.csv(matriz_comp_larga, file = paste("../00baseDatos/tablas/matriz_comp_larga","csv",sep="."), row.names = FALSE)
