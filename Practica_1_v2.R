# PRÁCTICA 1 - CUBO OLAP PARA LIBRERÍAS "PÁGINAS & LETRAS"
# Análisis Multidimensional de Ventas - Minería de Datos

library(plotly)
library(dplyr)
library(readxl)
library(lubridate)
library(writexl)

# Crear carpeta de datos si no existe
if (!dir.exists("datos")) {
  dir.create("datos")
}

# =============================================================================
# GENERACIÓN Y GUARDADO DE DATOS SINTÉTICOS
# =============================================================================

set.seed(123)

# FUENTE 1: DATOS DE VENTAS PRINCIPALES (Sistema POS)
ventas_principal <- data.frame(
  Fecha = seq(as.Date("2022-01-01"), as.Date("2024-12-31"), by = "month"),
  Producto = sample(c("Libros", "Revistas", "Cuadernos", "Ebooks", "Material Oficina"), 
                    36, replace = TRUE),
  Region = sample(c("Norte", "Sur", "Este", "Oeste"), 36, replace = TRUE),
  Canal = sample(c("Online", "Tienda Física"), 36, replace = TRUE, prob = c(0.4, 0.6)),
  Ventas = round(rnorm(36, mean = 5000, sd = 1500)),
  Unidades = sample(50:500, 36, replace = TRUE)
)

write.csv(ventas_principal, "datos/ventas_principal.csv", row.names = FALSE)

# FUENTE 2: DATOS DE INVENTARIO (Sistema de Almacén)
inventario <- data.frame(
  Producto = c("Libros", "Revistas", "Cuadernos", "Ebooks", "Material Oficina"),
  Costo_Unitario = c(150, 50, 80, 100, 120),
  Stock_Actual = c(1200, 800, 1500, 0, 900),
  Proveedor = c("Editorial Norte", "Distribuidora Sur", "Fábrica Este", "Digital Global", "Oficina Central")
)

write.csv(inventario, "datos/inventario.csv", row.names = FALSE)

# FUENTE 3: DATOS DE CLIENTES (CRM)
clientes <- data.frame(
  Region = c("Norte", "Sur", "Este", "Oeste"),
  Clientes_Registrados = c(12500, 9800, 11200, 8700),
  Satisfaccion_Promedio = c(4.2, 4.5, 4.1, 4.3),
  Ticket_Promedio = c(350, 420, 380, 320)
)

write.csv(clientes, "datos/clientes.csv", row.names = FALSE)

# FUENTE 4: DATOS EXTERNOS - INDICADORES ECONÓMICOS
economia <- data.frame(
  Fecha = seq(as.Date("2022-01-01"), as.Date("2024-12-31"), by = "quarter"),
  IPC = c(rep(4.5, 4), rep(5.2, 4), rep(4.8, 4)),
  Tasa_Desempleo = c(rep(3.8, 4), rep(4.1, 4), rep(3.9, 4))
)

write.csv(economia, "datos/economia.csv", row.names = FALSE)

# =============================================================================
# CARGA DE DATOS DESDE ARCHIVOS (SIMULANDO MULTIPLES FUENTES)
# =============================================================================

ventas_cargado <- read.csv("datos/ventas_principal.csv", stringsAsFactors = FALSE)
inventario_cargado <- read.csv("datos/inventario.csv", stringsAsFactors = FALSE)
clientes_cargado <- read.csv("datos/clientes.csv", stringsAsFactors = FALSE)
economia_cargado <- read.csv("datos/economia.csv", stringsAsFactors = FALSE)

# Convertir Fecha a tipo Date
ventas_cargado$Fecha <- as.Date(ventas_cargado$Fecha)
economia_cargado$Fecha <- as.Date(economia_cargado$Fecha)

# =============================================================================
# INTEGRACIÓN Y TRANSFORMACIÓN DE DATOS (ETL)
# =============================================================================

# Enriquecer datos de ventas con información de otras fuentes
ventas_enriquecidas <- ventas_cargado %>%
  mutate(
    Año = year(Fecha),
    Mes = month(Fecha),
    Trimestre = quarter(Fecha)
  ) %>%
  left_join(inventario_cargado, by = "Producto") %>%
  left_join(clientes_cargado, by = "Region") %>%
  mutate(
    Costo_Total = Unidades * Costo_Unitario,
    Margen_Bruto = Ventas - Costo_Total,
    Rentabilidad = (Margen_Bruto / Ventas) * 100,
    Eficiencia_Ventas = Ventas / Clientes_Registrados
  )

# =============================================================================
# CREACIÓN DEL CUBO OLAP
# =============================================================================

# Agregación multidimensional para el cubo
cubo_ventas <- ventas_enriquecidas %>%
  group_by(Año, Producto, Region, Canal) %>%
  summarise(
    Ventas_Totales = sum(Ventas),
    Unidades_Totales = sum(Unidades),
    Margen_Promedio = mean(Margen_Bruto),
    Rentabilidad_Promedio = mean(Rentabilidad),
    Eficiencia_Promedio = mean(Eficiencia_Ventas),
    .groups = "drop"
  ) %>%
  filter(Ventas_Totales > 0)  # Eliminar combinaciones sin ventas

# =============================================================================
# VISUALIZACIÓN 3D INTERACTIVA
# =============================================================================

# Mapeo de coordenadas para dimensiones
coordenadas <- list(
  Año = setNames(0:2, 2022:2024),
  Producto = setNames(0:4, unique(cubo_ventas$Producto)),
  Region = setNames(0:3, unique(cubo_ventas$Region))
)

cubo_plot <- cubo_ventas %>%
  mutate(
    x = coordenadas$Año[as.character(Año)],
    y = coordenadas$Producto[Producto],
    z = coordenadas$Region[Region],
    color_canal = ifelse(Canal == "Online", 1, 0)
  )

# Crear visualización 3D
fig <- plot_ly(
  cubo_plot,
  x = ~x, y = ~y, z = ~z,
  color = ~color_canal,
  colors = c("#1f77b4", "#ff7f0e"),
  type = "scatter3d",
  mode = "markers",
  size = ~Ventas_Totales/300,
  text = ~paste(
    "<b>", Producto, "</b>",
    "<br>Año:", Año,
    "<br>Región:", Region,
    "<br>Canal:", Canal,
    "<br>Ventas: $", format(Ventas_Totales, big.mark = ","),
    "<br>Unidades:", Unidades_Totales,
    "<br>Rentabilidad:", round(Rentabilidad_Promedio, 1), "%"
  ),
  hoverinfo = "text",
  marker = list(
    opacity = 0.8,
    line = list(width = 1, color = "darkgray")
  )
) %>%
  layout(
    title = list(
      text = "<b>CUBO OLAP - Análisis Multidimensional de Ventas</b><br><sub>Librerías Páginas & Letras 2022-2024</sub>",
      font = list(size = 14)
    ),
    scene = list(
      xaxis = list(title = "AÑO", tickvals = 0:2, ticktext = 2022:2024),
      yaxis = list(title = "PRODUCTO", tickvals = 0:4, 
                   ticktext = unique(cubo_plot$Producto)),
      zaxis = list(title = "REGIÓN", tickvals = 0:3, 
                   ticktext = unique(cubo_plot$Region)),
      camera = list(eye = list(x = 1.5, y = 1.5, z = 1.2))
    ),
    annotations = list(
      list(
        x = 0.02, y = 0.98,
        xref = "paper", yref = "paper",
        text = "🔵 Online 🟠 Tienda Física<br>📊 Tamaño = Volumen ventas",
        showarrow = FALSE,
        bgcolor = "white",
        bordercolor = "gray"
      )
    )
  )

# =============================================================================
# ANÁLISIS ESTRATÉGICO
# =============================================================================

# KPIs principales
kpis_estrategicos <- cubo_ventas %>%
  group_by(Año) %>%
  summarise(
    Total_Ventas = sum(Ventas_Totales),
    Crecimiento_Anual = (Total_Ventas / lag(Total_Ventas) - 1) * 100,
    .groups = "drop"
  )

# Análisis por canal
analisis_canal <- cubo_ventas %>%
  group_by(Canal, Año) %>%
  summarise(
    Participacion = sum(Ventas_Totales) / sum(cubo_ventas$Ventas_Totales) * 100,
    .groups = "drop"
  )

print("=== ANÁLISIS ESTRATÉGICO ===")
print(kpis_estrategicos)
print(analisis_canal)

# Mostrar visualización
fig


# Diagrama más elaborado
library(ggplot2)
library(ggforce)

df <- data.frame(
  x = c(0, 1, 0, -1, 0),
  y = c(1, 0, -1, 0, 0),
  tipo = c("Dimensión", "Dimensión", "Dimensión", "Dimensión", "Hechos"),
  label = c("TIEMPO", "PRODUCTO", "CANAL", "REGION", "HECHOS\nVENTAS"),
  detalle = c("Año, Mes, Trimestre", "Categoría, Proveedor", "Tipo de Canal", "Zona Geográfica", "Medidas Principales")
)

ggplot(df, aes(x = x, y = y)) +
  geom_circle(aes(x0 = x, y0 = y, r = 0.3, fill = tipo), 
              data = df[5, ], alpha = 0.7) +
  geom_segment(aes(xend = 0, yend = 0), 
               arrow = arrow(length = unit(0.2, "cm")), 
               color = "blue", size = 1) +
  geom_label(aes(label = label, fill = tipo), size = 3) +
  geom_text(aes(label = detalle, y = y - 0.4), size = 2.5) +
  scale_fill_manual(values = c("Dimensión" = "lightcoral", "Hechos" = "lightblue")) +
  coord_fixed() +
  theme_void() +
  theme(legend.position = "none") +
  labs(title = "ARQUITECTURA DIMENSIONAL - MODELO ESTRELLA")

ggsave("cubo_estructura.png", width = 8, height = 6, dpi = 300)
###############################

# =============================================================================
# GENERAR DIAGRAMA DE LA ESTRUCTURA DEL CUBO
# =============================================================================

library(diagram)
library(plotrix)

# Crear diagrama de la estructura dimensional
png("cubo_estructura.png", width = 800, height = 600, res = 150)

par(mar = c(0, 0, 0, 0))
plot(0, 0, type = "n", xlim = c(-1, 1), ylim = c(-1, 1), 
     axes = FALSE, xlab = "", ylab = "")

# Dibujar cubo central (hechos)
plotrix::draw.circle(0, 0, 0.15, col = "lightblue", border = "darkblue")
text(0, 0, "HECHOS\nVentas\nUnidades\nMargen", cex = 0.8, font = 2)

# Dimensiones alrededor
dimensions <- data.frame(
  x = c(0, 0.7, 0, -0.7),
  y = c(0.7, 0, -0.7, 0),
  labels = c("TIEMPO", "PRODUCTO", "CANAL", "REGION"),
  details = c("Año, Mes, Trimestre", "Categoría, Proveedor", "Online, Tienda", "Norte, Sur, Este, Oeste")
)

# Dibujar dimensiones
for(i in 1:nrow(dimensions)) {
  arrows(dimensions$x[i] * 0.2, dimensions$y[i] * 0.2, 
         dimensions$x[i] * 0.6, dimensions$y[i] * 0.6, 
         length = 0.1, col = "darkred")
  plotrix::draw.circle(dimensions$x[i] * 0.8, dimensions$y[i] * 0.8, 0.12, 
                       col = "lightcoral", border = "darkred")
  text(dimensions$x[i] * 0.8, dimensions$y[i] * 0.8, 
       dimensions$labels[i], cex = 0.7, font = 2)
  text(dimensions$x[i] * 0.8, dimensions$y[i] * 0.8 - 0.15, 
       dimensions$details[i], cex = 0.5)
}

title("ARQUITECTURA DEL CUBO OLAP - MODELO ESTRELLA", line = -1, cex.main = 0.9)

dev.off()

# Mensaje de confirmación
cat("Diagrama de estructura guardado como: cubo_estructura.png\n")
