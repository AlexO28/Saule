library(shiny)
listfirst <- list(
"Коля-ещё-один-валюта:M20569200009"=99,
"Коля-новейший-валюта:MB0177810005"=18,
"Коля-акции:L10+00000F07"=98.5,
"Коля-акции-2:L23+00000F20"=98.4,
"Игорь-новый-валюта:MB0177810925"=16.5,
"Коля-новый-валюта:MB0177805974"=12,
"Коля-новый-валюта:MB0177810488"=20,
"Ашот-новый-валюта:MB0177810421"=19,
"Саратов-новый-валюта:MB0177810997"=26,
"Леша-новый-валюта:MB0177810692"=22,
"Ирина-1-валюта:MB0177810834"=24,
"Ирина-2-валюта(ex-shabanov):MB0177810693"=23,
"Ирина-3-валюта:MB0177800428"=23.5,
"Ninth:MB0177810926"=96,
"Олег-валюта:MB0177808169"=13,
"Игорь-старый-валюта:MB0177809359"=16,
"Ашот-старый-валюта:MB0177809432"=17,
"Саратов-старый-валюта:MB0177810502"=21,
"HFT-валюта:MB0177809279"=15,
"X:MB0009205821"=9,
"X:MB0009210296"=10,
"X:MB0177801778"=11,
"X:MB0177810926"=25
)
listsecond <- list(
"Коля-ещё-один-фьючерс:R0L0LL4"=98,
"Коля-новейший-фьючерс:R0L0L16"=43,
"Коля-фьючерс-для-акций:R0L0LL1"=97,
"Коля-фьючерс-для-акций-2:R0L0L3L"=96.9,
"Игорь-новый-фьючерс:R0L0LL8"=56,
"Коля-новый-фьючерс:R0L0L19"=46,
"Ашот-новый-фьючерс:R0L0L21"=47,
"Саратов-новый-фьючерс:R0L0L22"=26,
"Леша-фьючерс:R0L0LL5"=53,
"Ирина-1-фьючерс:R0L0LL7"=55,
"Ирина-2-фьючерс(ex-shabanov):R0L0LL6"=54,
"Ирина-3-фьючерс:R0L0L2L"=54.5,
"Ninth:R0L0LL9" = 95,
"Олег-фьючерс:R0L0L00"=35,
"Игорь-старый-фьючерс:R0L0L13"=42,
"Ашот-старый-фьючерс:R0L0LL3"=51,
"Саратов-старый-фьючерс:R0L0L17"=44,
"HFT-фьючерс:R000LL0"=33,
"Вова-фьючерс:R0L0L7L" = 91,
"X:R000L00"=27,
"X:R000L02"=28,
"X:R000L03"=29,
"X:R000L04"=30,
"X:R000L07"=31,
"X:R000L12"=32,
"X:R0L0L02"=36,
"X:R0L0L04"=37,
"X:R0L0L06"=38,
"X:R0L0L08"=39,
"X:R0L0L10"=40,
"X:R0L0L11"=41,
"X:R0L0LL9"=57
)

#listofassets <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, 
#                               "EUR_RUB__TOM@CETS" = 5, "EUM6@FORTS" = 6, "EUU6@FORTS" = 7,
#                               "SBER@TQBR" = 8, "SRM6@FORTS" = 9, "SRU6@FORTS" = 10,
#                               "GAZP@TQBR" = 11, "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
#                               "LKOH@TQBR" = 14, "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
#                               "VTBR@TQBR" = 17, "VBM6@FORTS" = 18, "VBU6@FORTS" = 19,
#                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21,
#                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23,
#                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25)
listofassets1 <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "USD000000TOD@CETS" = 2.1,
                               "EUR_RUB__TOM@CETS" = 5,
                               "SBER@TQBR" = 8,
                               "GAZP@TQBR" = 11,
                               "LKOH@TQBR" = 14, 
                               "VTBR@TQBR" = 17,
                               "SBERP@TQBR" = 17.1,
                               "ROSN@TQBR" = 17.2,
                               "GMKN@TQBR" = 17.3,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5, 
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25, "RIZ6@FORTS" = 25.5)
listofassets2 <- list("NA" = 1, "SI@FORTS" = 0, "EU@FORTS" = -1, 
                               "SR@FORTS" = 0.1, "GZ@FORTS" = 0.2,
                               "LK@FORTS" = 0.3, "VB@FORTS" = 0.4,
                               "GM@FORTS" = 0.5, "RN@FORTS" = 0.6,
                               "SP@FORTS" = 0.7,
                               "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, 
                               "EUM6@FORTS" = 6, "EUU6@FORTS" = 7,
                               "SRM6@FORTS" = 9, "SRU6@FORTS" = 10,
                               "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
                               "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
                               "VBM6@FORTS" = 18, "VBU6@FORTS" = 19,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5,
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25, "RIZ6@FORTS" = 25.5)
#pageWithSidebar
shinyUI(fluidPage(
	# Application title
	headerPanel("Saule"),

	sidebarPanel(width = 15,
		fluidRow(
                  column(2,
                    checkboxInput("OnOff", label = "Вкл.", value = FALSE),
                    radioButtons("TabMode", label = "Таблица сделок", choices = list(
                                                                                    "Простая таблица" = 1,
                                                                                    "Со сведением сделок" = 2),
                                selected = 1),
                    numericInput("bank", label = "Денег на счету", value = 0)
                  ),
                  column(2, 
                    dateInput("datestart", label = "Данные с"),
                    dateInput("dateend", label = "Данные по"),
                    textInput("timestart", label = "Время с", value = "00:00:00"),
                    textInput("timeend", label = "Время по", value = "23:59:59")
                  ),
                  column(2, 
                    selectInput("Sec1", label = "Первая нога", choices = listofassets1, selected = 2),
                    selectInput("Sec2", label = "Вторая нога", choices = listofassets2, selected = 0),
					numericInput("numofcreditdays", label = "Число дней с кредитом", value = NA)
                  ),
                  column(2, 
                    #textInput("Port1", label = "Портфель 1", value = "MB0177810692"),
                    #textInput("Port2", label = "Портфель 2", value = "R0L0LL5")
                    selectInput("Port1", label = "Портфель 1", choices = listfirst, selected = 22),
                    selectInput("Port2", label = "Портфель 2", choices = listsecond, selected = 53)
                  ),
                  column(2,
                    radioButtons("RadChoice", label = "Оценка закрытия по", choices = list("По сделкам" = 1, 
                                                                                           "По введённой ставке" = 2)),
                    numericInput("stavka", label = "Закрытие позы по ставке", value = NA),
					numericInput("creditstavka", label = "Ставка по кредиту", value = 10)
                  ),
                  column(2, 
                    numericInput("pos", label = "Начальная поза по первой ноге", value = 0),
                    textInput("compat1", label = "Шаблон по первой ноге", value = ""),
                    textInput("compat2", label = "Шаблон по второй ноге", value = "")
                  )
		)
  ),

	mainPanel(
             #plotOutput("resPlot")
          tabsetPanel(
             tabPanel("Результат",
               imageOutput("saulenew")
             ),
             tabPanel("Таблица", 
               tableOutput("tab")
             ),
             tabPanel("Проскальзывание",
               tableOutput("slippage")
             ),
             tabPanel("Фильтр-контроль",
               tableOutput("filter")
             ),
             tabPanel("Результат (старая версия)",
               imageOutput("saule")
             )
          )
 	  )
))
