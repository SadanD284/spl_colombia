# Construye la correspondencia CIIU Rev. 4 A.C. -> actividades de la matriz
# insumo-producto (MIP) del DANE, base 2015 (68 y 25 actividades) y las 12
# agrupaciones del PIB departamental.
#
# Fuente de las actividades: DANE, "Tabla correlativa de actividades
# económicas" (anexo 2 de la metodología MIP, DSO-MIP-MET-001).
# Las reglas CIIU -> actividad MIP se construyeron a partir de las
# descripciones de cada actividad MIP (que citan el contenido CIIU) y se
# aplican por prefijo: se usa la regla de prefijo más largo (clase de 4
# dígitos, grupo de 3 o división de 2). DEBEN REVISARSE antes de usarse en
# investigación publicada.
#
# Ejecutar desde la raíz del paquete: Rscript data-raw/ciiu_mip.R

library(dplyr)
devtools::load_all(".")
options(splcolombia.cache = "data-raw/cache")

url <- "https://www.dane.gov.co/files/investigaciones/fichas/cuentas-nacionales/DSO-MIP-MET-001-anexo2-nomenclatura-actividades-economicas.xlsx"
x <- readxl::read_excel(descargar(url), col_names = FALSE, skip = 4, col_types = "text")
act <- tibble(cod_mip68 = x[[3]], actividad_mip68 = x[[4]], cod_mip25 = x[[8]],
              actividad_mip25 = x[[9]]) |>
  filter(grepl("^(A0|[0-9])", cod_mip68)) |>
  tidyr::fill(cod_mip25, actividad_mip25) |>
  mutate(cod_mip68 = gsub(" ", "", cod_mip68),
         across(everything(), ~ gsub("\\s+", " ", trimws(.x))))
stopifnot(nrow(act) == 68)
mip_actividades <- act

reglas <- tribble(
  ~ciiu, ~cod_mip68,
  "01", "A0101", "0123", "003", "014", "A0102", "015", "A0101", "016", "A0101",
  "017", "A0102", "02", "A02", "03", "A03",
  "05", "17", "06", "018", "07", "019", "08", "020", "09", "021-022",
  "101", "023-024-025", "102", "034", "103", "026", "104", "027",
  "105", "028-032-035", "106", "029", "107", "030-031",
  "1081", "028-032-035", "1082", "033", "1083", "028-032-035",
  "1084", "034", "1089", "034", "109", "028-032-035",
  "11", "036", "12", "036", "13", "037", "14", "038", "15", "039", "16", "040",
  "17", "041-042", "18", "041-042", "19", "043-044", "20", "045-046",
  "21", "047", "22", "048", "23", "049", "24", "050-051", "25", "050-051",
  "26", "052", "27", "052", "28", "053-057", "29", "054", "30", "054",
  "31", "055", "32", "056", "33", "053-057",
  "351", "058-059-060", "352", "061", "353", "061", "36", "062", "37", "063",
  "381", "064", "382", "064", "383", "065", "39", "066",
  "41", "067", "42", "068", "43", "069",
  "45", "070", "4520", "071", "4542", "071", "46", "070", "47", "070",
  "49", "072-074", "50", "073", "51", "075", "52", "076", "53", "077",
  "55", "078", "56", "079-080",
  "58", "081-082-084", "59", "081-082-084", "60", "081-082-084", "61", "083",
  "62", "081-082-084", "63", "081-082-084",
  "64", "085-086", "65", "087", "66", "088", "68", "089",
  "69", "090-093", "70", "090-093", "71", "090-093", "72", "090-093",
  "73", "090-093", "74", "090-093", "75", "090-093",
  "77", "094-097", "78", "094-097", "79", "094-097", "80", "094-097",
  "81", "094-097", "82", "094-097",
  "84", "098-099", "85", "100-101", "86", "102-103", "87", "102-103", "88", "102-103",
  "90", "104-106", "91", "104-106", "92", "104-106", "93", "104-106",
  "94", "107-108", "95", "107-108", "96", "107-108", "97", "109", "98", "109"
)
stopifnot(all(reglas$cod_mip68 %in% act$cod_mip68))
faltan <- setdiff(act$cod_mip68, reglas$cod_mip68)
if (length(faltan)) message("Actividades MIP sin regla CIIU: ", paste(faltan, collapse = ", "))

# Sección CIIU y agrupación del PIB departamental (12 agrupaciones) por división
seccion_de_division <- function(d) {
  d <- as.integer(d)
  cut(d, breaks = c(0, 3, 9, 33, 35, 39, 43, 47, 53, 56, 63, 66, 68, 75, 82, 84, 85, 88, 93, 96, 98, 99),
      labels = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", "M", "N",
                 "O", "P", "Q", "R", "S", "T", "U"), right = TRUE) |> as.character()
}
pib12 <- c(A = "A", B = "B", C = "C", D = "D+E", E = "D+E", F = "F", G = "G+H+I",
           H = "G+H+I", I = "G+H+I", J = "J", K = "K", L = "L", M = "M+N", N = "M+N",
           O = "O+P+Q", P = "O+P+Q", Q = "O+P+Q", R = "R+S+T", S = "R+S+T", T = "R+S+T",
           U = "R+S+T")

ciiu_mip <- reglas |>
  left_join(act, by = "cod_mip68") |>
  mutate(seccion = seccion_de_division(substr(ciiu, 1, 2)),
         cod_pib12 = unname(pib12[seccion])) |>
  arrange(ciiu)
stopifnot(!anyNA(ciiu_mip$seccion))

save(ciiu_mip, file = "data/ciiu_mip.rda", compress = "xz")
save(mip_actividades, file = "data/mip_actividades.rda", compress = "xz")
