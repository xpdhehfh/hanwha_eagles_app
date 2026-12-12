#install.packages("showtext")
library(showtext)
font_add_google("Nanum Gothic", "nanumgothic")
showtext.auto()
library(curl)

library(shiny)
library(ggplot2)
library(dplyr) #데이터 가공을 위한 파이프 연산자(%>%)와 mutate(), filter(), select() 함수를 제공
library(ggrepel) #산점도에서 선수 이름 텍스트가 서로 겹치지 않도록 자동으로 위치를 밀어내어 배치(geom_text_repel)해 주는 패키지

# ------------------------------------------------------------------------------
# 1. 데이터 불러오기

# 파일 불러오기 + 볼넷비율(BB_pct) 자동 계산
batters <- read.csv("batters.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE) %>%
  mutate(
    BB_pct = round(BB / PA * 100, 1)
  )

#read.csv(): 작업 폴더에 있는 CSV 파일을 데이터프레임으로 불러온다.
#fileEncoding = "UTF-8": 한글(선수 이름, 포지션 등)이 깨지지 않도록 인코딩을 명시한다.
#stringsAsFactors = FALSE: 문자열 데이터를 범주형이 아닌 일반 문자형으로
#                          읽어와 이후 필터링이나 경로 결합 시 오류를 방지한다.

#mutate(): 원본 CSV에 없는 파생변수를 계산하여 새 열로 추가한다.
#BB_pct = 볼넷 비율, BB = 볼넷, PA = 타석
#K9,BB9 = 9이닝당 탈삼진과 볼넷, IP : 소화이닝

pitchers <- read.csv("pitchers.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE) %>%
  mutate(
    K9  = round(SO / IP * 9, 2),
    BB9 = round(BB / IP * 9, 2)
  )


# ------------------------------------------------------------------------------
# 2. UI 구성 

ui <- navbarPage(
  title = "2026 한화이글스 1군 선수 기록 대시보드",
  
  #타자 기록 분석
  tabPanel(
    title = "타자 기록",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          inputId = "batter_name",
          label = "타자 선택:",
          choices = batters$name
        ),
        hr(),
        h4("선수 프로필 사진"),
        imageOutput("batter_photo", height = "210px"),
        hr(),
        h4("부상 이력 / 특이사항"),
        verbatimTextOutput("batter_injury")
      ),
      mainPanel(
        h4("선택 선수 주요 기록"),
        tableOutput("batter_table"),
        hr(),
        fluidRow(
          column(6, plotOutput("batter_bar")),
          column(6, plotOutput("batter_scatter"))
        )
      )
    )
  ),
  
#navbarPage(): 화면 최상단에 메뉴 탭 바를 생성하는 최상위 레이아웃. 내부에 여러 개의 
#              tabPanel()을 넣어 페이지를 전환한다.
#tabPanel(title = "타자 기록", ): 상단 메뉴바의 개별 탭(타자 기록 / 투수 기록)을 정의한다.
#sidebarLayout(sidebarPanel(), mainPanel()): 화면을 좌측 좁은 영역(입력 및 프로필 
#                                                  요약)과 우측 넓은 영역(표와 그래프)의 
#                                                  2단으로 분할한다.
#드롭다운 선택 상자를 만든다.
#hr() / h4(): hr()은 가로 구분, h4()는 4단계 크기의 소제목 텍스트를 출력한다.
#h4("제목"): 패널 내부 소제목에 가장 알맞은 중간·소형 굵은 글씨
#height = "210px"를 지정해 사진 아래의 부상 이력 제목과 겹치지 않도록 세로 공간을 확보한다.
#verbatimTextOutput("batter_injury"): 서버의 output$batter_injury 텍스트를 회색 배경의 고정폭 박스 형태로 출력한다.
#tableOutput("batter_table"): 서버의 output$batter_table 데이터프레임을 HTML 표 형태로 출력한다.
#fluidRow(column(6, ), column(6, )): 웹 표준 12그리드 시스템을 이용해 가로 한 줄을
#6칸씩 절반으로 나누어 막대그래프와 산점도를 좌우 나란히 배치한다.
  
  
  #투수 기록 분석
  tabPanel(
    title = "투수 기록",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          inputId = "pitcher_name",
          label = "투수 선택:",
          choices = pitchers$name
        ),
        hr(),
        h4("선수 프로필 사진"),
        imageOutput("pitcher_photo", height = "210px"),
        hr(),
        h4("부상 이력 / 특이사항"),
        verbatimTextOutput("pitcher_injury")
      ),
      mainPanel(
        h4("선택 선수 주요 기록"),
        tableOutput("pitcher_table"),
        hr(),
        fluidRow(
          column(6, plotOutput("pitcher_bar")),
          column(6, plotOutput("pitcher_scatter"))
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 3. Server


server <- function(input, output, session) {
  
  # ----------------------------------------------------------------------------
  # [타자] 반응형 데이터 및 출력
  selected_batter <- reactive({
    batters %>% filter(name == input$batter_name)
  })
  
#reactive(): 사용자의 입력(input$batter_name)이 바뀔 때만 자동으로 재실행되어 해당
#            선수 1명의 행만 추출하고 그 결과를 임시 저장한다.
#reactive()는 사용자가 화면에서 선수를 바꿀 때마다, 
#그 변화를 감지해 자동으로 데이터를 다시 뽑아주는 실시간 연동 변수(반응형 표현식)이다.
#드롭다운에서 선택한 선수의 데이터를 사진, 부상 이력, 기록 표, 그래프 두 개까지 총 다섯 곳에서
#공통으로 써야 하기 때문에 만들었다. reactive()로 묶어두면 선수가 바뀔 때마다 필터링 연산을 
#한 번만 실행해 결과를 캐싱하므로, 코드 중복을 줄이고 대시보드 반응 속도를 높일 수 있다.  
    
  # 프로필 사진 
  output$batter_photo <- renderImage({
    list(
      src = paste0("www/", selected_batter()$photo),
      contentType = "image/png",
      width = 160,
      height = 200,
      alt = selected_batter()$name
    )
  }, deleteFile = FALSE)
  
#renderImage(): 프로젝트 내 www/ 폴더에 저장된 이미지 파일을 불러와 화면에 출력
#반드시 list() 형태로 파일 경로(src)와 가로·세로 크기(width, height)를 반환해야 한다.
#renderImage()는 단순히 파일 이름만 받는 것이 아니라, 파일 위치·확장자 종류·가로세로
#크기 등 여러 정보를 한꺼번에 요구한다.
  
#src는 source(원본 파일 경로)의 약자  
#paste0("www/", selected_batter()$photo): 공백 없이 문자열을 연결해 "www/51.png" 
#                                         형태의 상대 경로를 만든다.
#alt는 alternative text(대체 텍스트)의 약자
  
#deleteFile = FALSE: 출력 후 원본 사진 파일이 삭제되지 않도록 보호하는 필수 옵션
#Shiny는 원래 R 코드가 즉석에서 임시 이미지를 생성해 화면에 보여준 뒤, 디스크 용량을
#아끼기 위해 그 파일을 지워버리는 기능(deleteFile = TRUE)을 염두에 두고 renderImage()를
#설계했다. 만약 deleteFile = FALSE를 적지 않거나 TRUE로 설정하면, 대시보드에서 선수를 
#한 번 클릭할 때마다 www 폴더에 있는 원본 선수 사진 파일이 실제로 삭제된다. 
#원본 사진을 지우지 말고 계속 유지하라는 뜻으로 반드시 FALSE를 넣어야 한다.

  # 부상 이력 출력
  output$batter_injury <- renderText({
    selected_batter()$injury_note
  })
  
#renderText(): 선택된 선수의 injury_note 열 텍스트를 반환
  
  # 기본 기록 표 출력
  output$batter_table <- renderTable({
    selected_batter() %>%
      select(
        이름 = name,
        등번호 = number,
        포지션 = pos,
        투타 = bats_throws,
        타율 = AVG,
        출루율 = OBP,
        장타율 = SLG,
        볼넷비율 = BB_pct,
        홈런 = HR
      )
  })
  
#renderTable(): select(새이름 = 기존열이름) 문법을 사용해 대시보드 표에 보여줄 9개 
#               핵심 열만 추출하면서 동시에 열 제목을 한글로 바꾼다.
  
  # 팀 평균 대비 핵심 지표 막대그래프
  output$batter_bar <- renderPlot({
    p <- selected_batter()
    
    comp_df <- data.frame(
      지표 = rep(c("타율(AVG)", "출루율(OBP)", "장타율(SLG)"), each = 2),
      구분 = factor(rep(c(p$name, "팀 평균"), times = 3), levels = c(p$name, "팀 평균")),
      수치 = c(
        p$AVG, mean(batters$AVG),
        p$OBP, mean(batters$OBP),
        p$SLG, mean(batters$SLG)
      )
    )
    
#comp_df 생성: ggplot2로 묶은 막대그래프를 그리기 위해 3개 지표 × 2개 구분(총 6행)의 
#세로형 데이터프레임을 즉석에서 만든다.
#rep(, each = 2): 각 지표 이름을 2번씩 연속 반복(ex:타율,타율,출루율,출루율)
#factor(, levels = c(p$name, "팀 평균")): 막대와 범례가 한글 가나다순으로 뒤바뀌지
#않고 선택한 선수(왼쪽) → 팀 평균(오른쪽) 순서로 고정되도록 levels를 지정한다.
#mean(batters$AVG) 등: 전체 타자 데이터에서 팀 평균값을 실시간으로 계산한다.
    
    ggplot(comp_df, aes(x = 지표, y = 수치, fill = 구분)) +
      geom_col(position = "dodge", width = 0.6) +
      geom_text(
        aes(label = round(수치, 3)),
        position = position_dodge(width = 0.6),
        vjust = -0.4,
        size = 4
      ) +
      ylim(0, max(comp_df$수치) * 1.15) +
      labs(
        title = paste0(p$name, " vs 팀 평균 주요 타격 지표"),
        x = "지표",
        y = "수치",
        fill = "구분"
      ) +
      theme_minimal(base_size = 13, base_family = "nanumgothic")
  })
  
#geom_col(position = "dodge", width = 0.6): 데이터프레임의 수치 열 값 그대로 막대 높이를 그린다.
#position = "dodge"는 두 막대를 누적하지 않고 좌우로 나란히 배치한다.
#width = 0.6 = 막대 쌍의 가로 폭을 지정한다.
#geom_text(): 각 막대 위에 수치를 표시한다. 막대와 가로 위치가 정확히 맞도록 position_dodge
#(width = 0.6)을 동일하게 주고, vjust = -0.4로 막대 꼭대기보다 약간 위로 띄운다.
#vjust = -0.4: 글자의 세로 위치를 미세 조정한다.
#size = 4: 막대 위에 표시되는 숫자의 글자 크기

#ylim(0, max(comp_df$수치) * 1.15): 막대 위에 적힌 숫자 라벨이 그래프 위쪽 테두리에 잘리지 않도록
#y축 최댓값에 15% 여유 공간을 준다.
#ylim(최솟값, 최댓값): y축의 표시 범위를 0부터 시작하도록 고정하고, 최댓값을 comp_df$수치 중 가장 
#큰 값의 1.15배(15% 여유)로 설정한다.  
  
#theme_minimal(): ggplot2 기본 테마의 어두운 회색 배경과 테두리 박스를 제거하고, 흰색 배경에 옅은 
#회색 격자선만 남기는 깔끔한 테마

  
  # 팀 전체 분포 산점도 + 선택 선수 강조
  output$batter_scatter <- renderPlot({
    p <- selected_batter()
    
    ggplot(batters, aes(x = OBP, y = SLG)) +
      geom_point(aes(size = HR), color = "gray60", alpha = 0.7) +
      geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "dashed") +
      geom_point(data = p, aes(size = HR), color = "red") +
      geom_text_repel(aes(label = name), size = 4) +
      labs(
        title = "팀 내 출루율(OBP) vs 장타율(SLG) 분포",
        subtitle = paste0("빨간색 점: ", p$name, " (점 크기: 홈런 수)"),
        x = "출루율 (OBP)",
        y = "장타율 (SLG)",
        size = "홈런(HR)"
      ) +
      theme_minimal(base_size = 13, base_family = "nanumgothic")
  })
 
#geom_point(aes(size = HR), color = "gray60", alpha = 0.7): 팀 전체 타자를 회색 반투명
#점으로 표시하며, 점 크기는 홈런 수에 비례하게 설정한다.
#geom_smooth(method = "lm", se = FALSE, ): 선형회귀(lm) 추세선을 점선으로 추가해 
#출루율과 장타율의 전반적인 상관관계를 보여준다.(se = FALSE는 회색 신뢰구간 음영 제거)
#geom_point(data = p, aes(size = HR), color = "red"): 전체 회색 점 위에 현재 선택된 
#선수(p)의데이터만 빨간색 점으로 덧그려 강조
#geom_text_repel(aes(label = name)): 모든 점에 선수 이름을 표시하되 글자끼리 겹치지 
#않도록 자동 배치
  
  # ----------------------------------------------------------------------------
  # [투수] 반응형 데이터 및 출력
  selected_pitcher <- reactive({
    pitchers %>% filter(name == input$pitcher_name)
  })
  
  # 프로필 사진
  output$pitcher_photo <- renderImage({
    list(
      src = paste0("www/", selected_pitcher()$photo),
      contentType = "image/png",
      width = 160,
      height = 200,
      alt = selected_pitcher()$name
    )
  }, deleteFile = FALSE)
  
  # 부상 이력 출력
  output$pitcher_injury <- renderText({
    selected_pitcher()$injury_note
  })
  
  # 기본 기록 표 출력
  output$pitcher_table <- renderTable({
    selected_pitcher() %>%
      select(
        이름 = name,
        등번호 = number,
        보직 = role,
        투타 = bats_throws,
        평균자책점 = ERA,
        WHIP = WHIP,
        소화이닝 = IP,
        탈삼진_9이닝 = K9,
        볼넷_9이닝 = BB9
      )
  })
  
  # 팀 평균 대비 핵심 지표 막대그래프
  output$pitcher_bar <- renderPlot({
    p <- selected_pitcher()
    
    comp_df <- data.frame(
      지표 = rep(c("평균자책점(ERA)", "WHIP", "9이닝당 볼넷(BB9)"), each = 2),
      구분 = factor(rep(c(p$name, "팀 평균"), times = 3), levels = c(p$name, "팀 평균")),
      수치 = c(
        p$ERA, mean(pitchers$ERA),
        p$WHIP, mean(pitchers$WHIP),
        p$BB9, mean(pitchers$BB9)
      )
    )
    
    ggplot(comp_df, aes(x = 지표, y = 수치, fill = 구분)) +
      geom_col(position = "dodge", width = 0.6) +
      geom_text(
        aes(label = round(수치, 2)),
        position = position_dodge(width = 0.6),
        vjust = -0.4,
        size = 4
      ) +
      ylim(0, max(comp_df$수치) * 1.15) +
      labs(
        title = paste0(p$name, " vs 팀 평균 주요 투구 지표"),
        x = "지표",
        y = "수치",
        fill = "구분"
      ) +
      theme_minimal(base_size = 13, base_family = "nanumgothic")
  })
  
  # 팀 전체 분포 산점도 + 선택 선수 강조
  output$pitcher_scatter <- renderPlot({
    p <- selected_pitcher()
    
    ggplot(pitchers, aes(x = IP, y = ERA)) +
      geom_point(aes(size = K9), color = "gray60", alpha = 0.7) +
      geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "dashed") +
      geom_point(data = p, aes(size = K9), color = "red") +
      geom_text_repel(aes(label = name), size = 4) +
      labs(
        title = "팀 내 소화 이닝(IP) vs 평균자책점(ERA) 분포",
        subtitle = paste0("빨간색 점: ", p$name, " (점 크기: 9이닝당 탈삼진)"),
        x = "소화 이닝 (IP)",
        y = "평균자책점 (ERA)",
        size = "9이닝당 탈삼진(K/9)"
      ) +
      theme_minimal(base_size = 13, base_family = "nanumgothic")
  })
}

shinyApp(ui, server)