library(shiny)
source("C:\\Saule\\CalculatePLForShiny.R")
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
GetStringByList <- function(aport, alist) {
  astr <- names(alist[alist == aport])
  pos <- regexpr(":", astr)
substr(astr, pos+1, nchar(astr))
}
# Define server logic required to plot various variables against mpg
shinyServer(function(input, output, session) {
  autoInvalidate <- reactiveTimer(51111, session)
 # output$saule <- renderImage({list(src = "C:\\Jarilo\\saule.jpg")},deleteFile = FALSE)
  output$saulenew <- renderImage({
    autoInvalidate()
      if (input$OnOff == FALSE) {
        # plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
        # text(x = 0.5, y = 0.5, "Тумблер выключен.", cex = 1.6, col = "black")
        list(src = "C:\\Saule\\saule.jpg", width = 400, height = 500)
      } else {
        jpeg("C:\\Saule\\lastpl.jpeg", width = 800, height = 600)
        MainPlCalcMod(input$datestart, input$dateend, input$Sec1, input$Sec2, input$RadChoice, input$stavka, input$pos, 
                   GetStringByList(input$Port1, listfirst), GetStringByList(input$Port2, listsecond),
                   input$compat1, input$compat2, input$bank, input$timestart, input$timeend, input$numofcreditdays, input$creditstavka)
        dev.off()
        list(src = "C:\\Saule\\lastpl.jpeg", width = 800, height = 600)
      }
    }, deleteFile = FALSE)
  output$saule <- renderImage({
    autoInvalidate()
      if (input$OnOff == FALSE) {
        # plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
        # text(x = 0.5, y = 0.5, "Тумблер выключен.", cex = 1.6, col = "black")
        list(src = "C:\\Saule\\saule.jpg", width = 400, height = 500)
      } else {
        jpeg("C:\\Saule\\lastpl.jpeg", width = 800, height = 600)
        MainPlCalc(input$datestart, input$dateend, input$Sec1, input$Sec2, input$RadChoice, input$stavka, input$pos, 
                   GetStringByList(input$Port1, listfirst), GetStringByList(input$Port2, listsecond),
                   input$compat1, input$compat2, input$bank)
        dev.off()
        list(src = "C:\\Saule\\lastpl.jpeg", width = 800, height = 600)
      }
    }, deleteFile = FALSE)
  output$tab <- renderTable({
    reactiveTimer(60000, session)
    if (input$OnOff == TRUE) {
      MainGetDealsTab(input$TabMode, input$datestart, input$dateend, input$Sec1, input$Sec2, 
                      GetStringByList(input$Port1, listfirst), GetStringByList(input$Port2, listsecond),
                      input$compat1, input$compat2, input$timestart, input$timeend)
    }
  }, digits = 6)
  output$slippage <- renderTable({
   reactiveTimer(60000, session)
    if (input$OnOff == TRUE) {
      MainSlippageCalc(input$datestart, input$dateend, input$Sec1, input$Sec2, 
                       GetStringByList(input$Port1, listfirst), GetStringByList(input$Port2, listsecond),
                       input$compat1, input$compat2, input$timestart, input$timeend)
    }
  })
  output$filter <- renderTable({
    if (input$OnOff == TRUE) {
      MainOrdersAndCommis(input$datestart, input$dateend, GetStringByList(input$Port1, listfirst), input$compat1)
    }
  })
})
