library(tidyverse)
library(leaflet)
library(htmlwidgets)

points <- read_csv("nonconformists.csv") |> 
  mutate(name = str_trim(name)) |> 
  separate(location, into = c("lat", "lon"), sep = ",\\s*", convert = TRUE)

routes <- tribble(
  ~id,              ~name,                              ~url,                                                                                                                   ~color,
  "vhutemas_azart", "От ВХУТЕМАСа до AZ ARTа",          "https://azart.moscow/events/ekskursionnyy-marshrut-ot-vkhutemasa-do-az-arta/",                                          "#e74c3c",
  "chistye_prudy",  "Арт-истории Чистых прудов",        "https://azart.moscow/events/ekskursionnyy-marshrut-art-istorii-chistykh-prudov-ot-maroseyki-do-furmannogo/",            "#3498db",
  "lubyanka",       "Арт-истории Лубянки",              "https://azart.moscow/events/ekskursionnyy-marshrut-art-istorii-lubyanki-ot-maroseyki-do-rozhdestvenki-/",               "#2ecc71",
  "lyubov",         "Любовь на Маросейке",              "https://azart.moscow/events/ekskursionnyy-marshrut-lyubov-na-maroseyke/",                                               "#9b59b6",
  "ivanovskaya",    "Арт-истории Ивановской горки",     "https://azart.moscow/events/",                                                                                          "#f39c12"
)

point_routes <- tribble(
  ~name,                                                          ~route_id,         ~order,
  "ВХУТЕМАС",                                                     "vhutemas_azart", 1,
  "«Красные дома» на Мясницкой",                                  "vhutemas_azart", 2,
  "Мастерская Кабакова",                                          "vhutemas_azart", 3,
  "Мастерская Виктора Пивоварова",                                "vhutemas_azart", 4,
  "ЦСИ AZ/ART",                                                   "vhutemas_azart", 5,

  "ЦСИ AZ/ART",                                                   "chistye_prudy",  1,
  "Мастерская Эрика Булатова",                                    "chistye_prudy",  2,
  "Сквот «Дом Витали»",                                           "chistye_prudy",  3,
  "Сквот «Фурманный переулок»",                                   "chistye_prudy",  4,

  "ЦСИ AZ/ART",                                                   "lubyanka",       1,
  "Школа Василия Ситникова",                                      "lubyanka",       2,
  "Выставка художников-нонконформистов в ЦДРИ",                   "lubyanka",       3,

  "ЦСИ AZ/ART",                                                   "lyubov",         1,

  "ЦСИ AZ/ART",                                                   "ivanovskaya",    1,
  "Сквот «Детский сад»",                                          "ivanovskaya",    2
)

route_links_by_point <- point_routes |> 
  left_join(
    routes |> rename(route_name = name, route_url = url, route_color = color),
    by = c("route_id" = "id")
  ) |> 
  group_by(name) |> 
  summarise(
    route_links = paste0(
      "<a href='", route_url, "' target='_blank' style='color:", route_color, 
      ";text-decoration:none'>▸ ", route_name, "</a>",
      collapse = "<br>"
    ),
    .groups = "drop"
  )

points <- points |> 
  left_join(route_links_by_point, by = "name")

type_palette <- colorFactor(
  palette = c("museum"     = "#c0392b",
              "studio"     = "#16a085",
              "squat"      = "#8e44ad",
              "exhibition" = "#d35400",
              "apartment"  = "#2980b9",
              "biography"  = "#7f8c8d"),
  domain  = c("museum", "studio", "squat", "exhibition", "apartment", "biography"),
  na.color = "#bdc3c7"
)

make_popup <- function(name, adress, description, source, route_links) {
  paste0(
    "<div style='max-width:300px;font-family:sans-serif'>",
    "<div style='font-weight:600;font-size:14px;margin-bottom:4px'>", name, "</div>",
    "<div style='color:#666;font-size:12px;margin-bottom:8px;font-style:italic'>", adress, "</div>",
    ifelse(!is.na(description) & description != "",
           paste0("<div style='font-size:13px;line-height:1.4'>", description, "</div>"), ""),
    ifelse(!is.na(source) & source != "",
           paste0("<div style='margin-top:8px'><a href='", source, "' target='_blank' style='font-size:12px'>Подробнее →</a></div>"), ""),
    ifelse(!is.na(route_links),
           paste0("<div style='margin-top:10px;padding-top:8px;border-top:1px solid #eee;font-size:12px'>",
                  "<b>Маршруты AZART:</b><br>", route_links, "</div>"), ""),
    "</div>"
  )
}

info_panel <- "
<details open style='background:white;padding:14px 16px;border-radius:8px;
                     max-width:340px;box-shadow:0 2px 8px rgba(0,0,0,0.12);
                     font-family:sans-serif;cursor:default'>
  <summary style='cursor:pointer;font-weight:600;font-size:15px;color:#222;
                   list-style:none;display:flex;justify-content:space-between;align-items:center'>
    <span>Москва нонконформистов</span>
    <span style='font-size:12px;color:#999;font-weight:400'>▾</span>
  </summary>
  <div style='font-size:12px;line-height:1.55;margin-top:12px;color:#444'>
    <p style='margin:0 0 10px 0'>Карта мест, связанных с историей советского неофициального искусства в Москве — мастерских, квартир, выставок и сквотов второй половины XX века.</p>
    <p style='margin:0 0 10px 0;font-weight:600;color:#222'>Как пользоваться:</p>
    <ul style='margin:0 0 10px 18px;padding:0'>
      <li>Цвет точки — тип места (легенда справа внизу).</li>
      <li>Наведите курсор — увидите название.</li>
      <li>Кликните — откроется описание со ссылками.</li>
      <li>В правом верхнем углу можно включить экскурсионные маршруты AZART. Клик по линии маршрута — переход к записи.</li>
    </ul>
    <p style='margin:10px 0 0 0;font-size:11px;color:#888'>Источники: материалы Музея AZ и ЦСИ AZ/ART, экскурсионные маршруты Людмилы Буркиной, статьи Wikipedia.</p>
  </div>
</details>
"

disclaimer <- "
<div style='background:white;padding:8px 10px;border-radius:4px;max-width:320px;
            font-size:11px;font-family:sans-serif;line-height:1.4;color:#555;
            box-shadow:0 1px 3px rgba(0,0,0,0.1)'>
  <b>Примечание:</b> часть адресов приблизительна — точные локации некоторых мастерских и квартир затруднительно установить по архивным материалам. Некоторые маркеры указывают на улицу или район, а не на конкретный дом.
</div>
"

m <- leaflet(points, options = leafletOptions(zoomControl = TRUE)) |> 
  addProviderTiles("CartoDB.Positron") |> 
  setView(lng = 37.625, lat = 55.760, zoom = 12) |> 
  addCircleMarkers(
    lng = ~lon, lat = ~lat,
    color = ~type_palette(type),
    fillColor = ~type_palette(type),
    fillOpacity = 0.85, radius = 8, stroke = TRUE, weight = 2, opacity = 1,
    label = ~name,
    popup = ~make_popup(name, adress, description, source, route_links)
  ) |> 
  addLegend(
    "bottomright", pal = type_palette,
    values = c("museum", "studio", "squat", "exhibition", "apartment", "biography"),
    title = "Тип места", opacity = 0.85,
    labFormat = labelFormat(transform = function(x) {
      recode(x,
             "museum"     = "Музей",
             "studio"     = "Мастерская",
             "squat"      = "Сквот",
             "exhibition" = "Выставка",
             "apartment"  = "Квартира",
             "biography"  = "Биографическое место")
    })
  ) |> 
  addControl(html = info_panel, position = "topleft")

for (i in seq_len(nrow(routes))) {
  route_pts <- point_routes |> 
    filter(route_id == routes$id[i]) |> 
    arrange(order) |> 
    left_join(points, by = "name") |> 
    filter(!is.na(lat))
  
  if (nrow(route_pts) >= 2) {
    m <- m |> 
      addPolylines(
        data = route_pts, lng = ~lon, lat = ~lat,
        color = routes$color[i], weight = 4, opacity = 0.6,
        group = routes$name[i],
        popup = paste0(
          "<div style='font-family:sans-serif'>",
          "<b>", routes$name[i], "</b><br><br>",
          "<a href='", routes$url[i], "' target='_blank'>Записаться на экскурсию AZART →</a>",
          "</div>"
        )
      )
  }
}

m <- m |> 
  addLayersControl(
    overlayGroups = routes$name,
    options = layersControlOptions(collapsed = FALSE, position = "topright")
  ) |> 
  hideGroup(routes$name) |> 
  addControl(html = disclaimer, position = "bottomleft")

m$sizingPolicy <- htmlwidgets::sizingPolicy(
  defaultWidth = "100%",
  defaultHeight = "100vh",
  padding = 0,
  browser.fill = TRUE
)

saveWidget(
  m,
  file = "index.html",
  selfcontained = TRUE,
  title = "Москва нонконформистов"
)
