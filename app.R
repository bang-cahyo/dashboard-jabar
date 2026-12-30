# Dashboard Peta Kemiskinan Kabupaten/Kota Jawa Barat 2025
# File ini dan dashboard_jabar.geojson harus berada dalam satu folder

library(shiny)
library(leaflet)
library(sf)

dash <- st_read("dashboard_jabar.geojson", quiet = TRUE)

warna_klaster <- c("Tinggi-Tinggi" = "#b2182b", "Rendah-Rendah" = "#2166ac",
                   "Tinggi-Rendah" = "#f4a582", "Rendah-Tinggi" = "#92c5de",
                   "Tidak signifikan" = "#d9d9d9")

pilihan <- c("Penduduk miskin (%)"      = "P0",
             "Rata-rata lama sekolah"   = "RLS",
             "Sanitasi layak (%)"       = "Sanitasi",
             "Pengangguran terbuka (%)" = "TPT",
             "ln PDRB per kapita"       = "lnPDRB",
             "Klaster LISA"             = "klaster",
             "Prediksi SAR"             = "prediksi_sar",
             "Residual SAR"             = "residual_sar")

ui <- fluidPage(
  titlePanel("Kemiskinan Kabupaten/Kota Jawa Barat 2025"),
  sidebarLayout(
    sidebarPanel(
      selectInput("var", "Pilih tampilan peta", pilihan),
      h4("Rincian wilayah"),
      tableOutput("rincian"),
      width = 4
    ),
    mainPanel(leafletOutput("peta", height = 600), width = 8)
  )
)

server <- function(input, output, session) {
  
  output$peta <- renderLeaflet({
    v <- input$var
    nilai <- dash[[v]]
    judul <- names(pilihan)[pilihan == v]
    
    pal <- if (v == "klaster") {
      colorFactor(unname(warna_klaster), levels = names(warna_klaster))
    } else if (v == "residual_sar") {
      batas <- max(abs(nilai))
      colorNumeric("RdBu", domain = c(-batas, batas), reverse = TRUE)
    } else if (v %in% c("RLS", "Sanitasi", "lnPDRB")) {
      colorNumeric("YlGn", domain = nilai)         # makin tinggi makin baik
    } else {
      colorNumeric("YlOrRd", domain = nilai)       # P0, TPT, prediksi
    }
    
    teks <- if (v == "klaster") nilai else round(nilai, 2)
    
    leaflet(dash) |>
      addTiles() |>
      addPolygons(layerId = ~kab_kota, fillColor = pal(nilai),
                  fillOpacity = 0.8, color = "#444444", weight = 1,
                  label = paste0(dash$kab_kota, ": ", teks),
                  highlightOptions = highlightOptions(weight = 3,
                                                      bringToFront = TRUE)) |>
      addLegend("bottomright", pal = pal, values = nilai, title = judul)
  })
  
  output$rincian <- renderTable({
    klik <- input$peta_shape_click$id
    validate(need(klik, "Klik salah satu kabupaten/kota pada peta."))
    d <- st_drop_geometry(dash[dash$kab_kota == klik, ])
    data.frame(
      Keterangan = c("Wilayah", names(pilihan)),
      Nilai = c(d$kab_kota,
                sapply(pilihan, function(k)
                  if (k == "klaster") d[[k]] else sprintf("%.2f", d[[k]])))
    )
  })
}

shinyApp(ui, server)