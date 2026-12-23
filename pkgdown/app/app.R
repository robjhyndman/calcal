library(shiny)
library(bslib)
library(calcal)
library(dplyr)
library(purrr)
library(ggplot2)

calendars <- list(
  "Western" = list(
    "Gregorian" = cal_gregorian,
    "ISO" = cal_iso,
    "Julian" = cal_julian,
    "Roman" = cal_roman,
    "Icelandic" = cal_icelandic,
    "French Revolutionary" = cal_french,
    "French Revolutionary (arithmetic)" = cal_afrench
  ),
  "Jewish and Samaritan" = list(
    "Hebrew" = cal_hebrew,
    "Hebrew (observational)" = cal_ohebrew,
    "Hebrew (observational, 30-day limit)" = cal_alt_ohebrew,
    "Samaritan" = cal_samaritan
  ),
  "Islamic" = list(
    "Islamic" = cal_islamic,
    "Islamic (observational)" = cal_oislamic,
    "Islamic (observational, 30-day limit)" = cal_alt_oislamic,
    "Saudi" = cal_saudi
  ),
  "Persian and Baháʼí" = list(
    "Persian" = cal_persian,
    "Persian (arithmetic)" = cal_apersian,
    "Baháʼí" = cal_bahai,
    "Baháʼí (astronomical)" = cal_astro_bahai
  ),
  "East Asian and Tibetan" = list(
    "Chinese" = cal_chinese,
    "Japanese" = cal_japanese,
    "Korean" = cal_korean,
    "Vietnamese" = cal_vietnamese,
    "Tibetan" = cal_tibetan
  ),
  "Hindu and Balinese" = list(
    "Hindu solar" = cal_hindu_solar,
    "Hindu solar (astronomical)" = cal_astro_hindu_solar,
    "Hindu solar (old)" = cal_old_hindu_solar,
    "Hindu lunar" = cal_hindu_lunar,
    "Hindu lunar (astronomical)" = cal_astro_hindu_lunar,
    "Hindu lunar (old)" = cal_old_hindu_lunar,
    "Balinese" = cal_balinese
  ),
  "African and ancient" = list(
    "Akan" = cal_akan,
    "Coptic" = cal_coptic,
    "Ethiopic" = cal_ethiopic,
    "Egyptian" = cal_egyptian,
    "Armenian" = cal_armenian,
    "Babylonian" = cal_babylonian
  ),
  "Mesoamerican" = list(
    "Mayan long count" = cal_mayan,
    "Mayan Haab" = cal_mayan_haab,
    "Mayan Tzolkin" = cal_mayan_tzolkin,
    "Mayan calendar round" = cal_mayan_round,
    "Aztec Xihuitl" = cal_aztec_xihuitl,
    "Aztec Tonalpohualli" = cal_aztec_tonalpohualli,
    "Aztec calendar round" = cal_aztec_round
  )
)

holidays <- list(
  "Christian" = list(
    "Epiphany" = epiphany,
    "Easter" = easter,
    "Orthodox Easter" = orthodox_easter,
    "Pentecost" = pentecost,
    "Advent" = advent,
    "Christmas" = christmas,
    "Orthodox Christmas" = orthodox_christmas
  ),
  "Jewish" = list(
    "Purim" = purim,
    "Passover" = passover,
    "Shavuot" = shavuot,
    "Rosh Hashanah" = rosh_hashanah,
    "Yom Kippur" = yom_kippur,
    "Sukkot" = sukkot,
    "Hanukkah" = hanukkah
  ),
  "Islamic" = list(
    "Islamic New Year" = islamic_new_year,
    "Mawlid" = mawlid,
    "Ramadan" = ramadan,
    "Eid al-Fitr" = eid_al_fitr,
    "Eid al-Adha" = eid_al_adha
  ),
  "Hindu" = list(
    "Hindu Lunar New Year" = hindu_lunar_new_year,
    "Mesha Sankranti" = mesha_sankranti,
    "Rama" = rama,
    "Shiva" = shiva,
    "Diwali" = \(year) diwali(year, method = "sunset")
  ),
  "Chinese and Tibetan" = list(
    "Chinese New Year" = chinese_new_year,
    "Qing Ming" = qing_ming,
    "Dragon Festival" = dragon_festival,
    "Tibetan New Year" = tibetan_new_year
  ),
  "Persian and Baháʼí" = list(
    "Naw-Ruz" = naw_ruz,
    "Baháʼí New Year" = bahai_new_year,
    "Feast of Ridvan" = feast_of_ridvan
  )
)

# Okabe-Ito colours closest to those associated with each tradition: purple
# (liturgical), blue (tekhelet), green, saffron, red and turquoise
tradition_colours <- c(
  "Christian" = "#CC79A7",
  "Jewish" = "#0072B2",
  "Islamic" = "#009E73",
  "Hindu" = "#E69F00",
  "Chinese and Tibetan" = "#D55E00",
  "Persian and Baháʼí" = "#56B4E9"
)

docs_url <- "https://pkg.robjhyndman.com/calcal/"

# Links open in a new tab, so the app does not need to restart on return
docs_link <- function(text, path = "") {
  a(text, href = paste0(docs_url, path), target = "_blank", rel = "noopener")
}

# pkgdown redirects as_*.html to the help page for each calendar
calendar_link <- function(name, cal) {
  path <- paste0("reference/as_", sub("_date$", "", cal$name), ".html")
  as.character(docs_link(name, path))
}

convert <- function(cals, date) {
  tibble(
    Calendar = imap_chr(cals, \(cal, name) calendar_link(name, cal)),
    Date = map_chr(cals, \(cal) format(as_date(date, cal))),
    Components = map_chr(cals, \(cal) {
      granularity_names(cal) |>
        discard(\(x) startsWith(x, "leap")) |>
        paste(collapse = ", ")
    })
  )
}

find_holidays <- function(traditions, year) {
  holidays[traditions] |>
    map(\(h) {
      map(h, \(f) tibble(date = as.Date(f(year)))) |>
        list_rbind(names_to = "holiday")
    }) |>
    list_rbind(names_to = "tradition")
}

ui <- page_navbar(
  title = tagList(img(src = "logo.png", alt = ""), "calcal"),
  window_title = "calcal",
  theme = bs_theme(
    primary = "#003036",
    "link-color" = "#00666b",
    base_font = font_google("Fira Sans", local = FALSE)
  ),
  navbar_options = navbar_options(bg = "#003036", theme = "dark"),
  header = tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  fillable = FALSE,
  nav_panel(
    "Convert a date",
    div(
      class = "date-panel",
      dateInput("date", "Gregorian date"),
      p(
        "Choose a date to see it in every calendar supported by calcal.",
        "Calendar names link to their documentation, which opens in a new tab."
      )
    ),
    layout_column_wrap(
      width = "550px",
      heights_equal = "row",
      !!!imap(names(calendars), \(group, i) {
        card(card_header(group), tableOutput(paste0("group", i)))
      })
    )
  ),
  nav_panel(
    "Holidays",
    layout_sidebar(
      sidebar = sidebar(
        numericInput(
          "year",
          "Gregorian year",
          as.integer(format(Sys.Date(), "%Y")),
          min = 1,
          max = 3000,
          step = 1
        ),
        checkboxGroupInput(
          "traditions",
          "Traditions",
          names(holidays),
          selected = names(holidays)
        )
      ),
      plotOutput("timeline", height = "750px")
    )
  ),
  nav_spacer(),
  nav_item(docs_link(tagList(
    "Documentation",
    span("↗", `aria-hidden` = "true"),
    span("(opens in a new tab)", class = "visually-hidden")
  )))
)

server <- function(input, output, session) {
  iwalk(unname(calendars), \(cals, i) {
    output[[paste0("group", i)]] <- renderTable(
      {
        req(input$date)
        convert(cals, input$date)
      },
      width = "100%",
      sanitize.text.function = identity
    )
  })

  # The date defaults to today in the user's time zone, unlike Sys.Date()
  observe(updateNumericInput(
    inputId = "year",
    value = as.integer(format(input$date, "%Y"))
  )) |>
    bindEvent(req(input$date))

  output$timeline <- renderPlot(
    {
      validate(
        need(input$traditions, "Choose at least one tradition."),
        need(
          isTRUE(input$year %in% 1:3000),
          "Enter a whole year between 1 and 3000."
        )
      )
      months <- seq(
        as.Date(gregorian_date(input$year, 1, 1)),
        by = "month",
        length.out = 13
      )
      find_holidays(input$traditions, input$year) |>
        mutate(holiday = reorder(holiday, desc(date), FUN = max)) |>
        ggplot(aes(x = date, y = holiday, colour = tradition)) +
        geom_point(size = 3) +
        geom_text(
          # Labels late in the year go to the left of the point
          aes(
            label = format(date, "%d %b"),
            hjust = if_else(date < months[11], -0.3, 1.3)
          ),
          colour = "#003036"
        ) +
        scale_colour_manual(values = tradition_colours) +
        scale_x_date(
          limits = range(months),
          breaks = months,
          minor_breaks = NULL,
          labels = c(month.abb, ""),
          expand = expansion(mult = 0.02)
        ) +
        labs(x = NULL, y = NULL, colour = "Tradition")
    },
    res = 96
  )
}

shinyApp(ui, server)
