library(shiny)
source('stats.R',encoding='UTF-8',local=TRUE)
source('code.R',encoding='UTF-8',local=TRUE)
survey<-jsonlite::fromJSON('data/survey.json',simplifyVector=FALSE)
survey$variables$BirthYear<-NULL
book<-jsonlite::fromJSON('data/textbook.json',simplifyVector=TRUE)
selectInput<-function(...)shiny::selectInput(...,selectize=FALSE)
tails<-c('雙尾：第一組 ≠ 第二組'='two','左尾：第一組 < 第二組'='left','右尾：第一組 > 第二組'='right')
methods<-c('獨立樣本 Z（母體變異數 σ² 已知）'='z','Student t（等變異數）'='pooled','Welch t（不假設等變異數）'='welch','配對 t（需配對資料）'='paired')
card<-function(...)div(class='lab-card',...)
hint<-function(...)p(class='hint',...)
diagrams<-function(r)div(class='diagram-scroll',style='max-width:900px;margin:0 auto',HTML(distribution_svg(r)))
table_html<-function(df){heads<-paste0('<th>',gsub('([zt])_(obt|cv)','\\1<sub>\\2</sub>',esc(names(df))),'</th>',collapse='');rows<-vapply(seq_len(nrow(df)),function(i)paste0('<tr>',paste0('<td>',esc(unlist(df[i,],use.names=FALSE)),'</td>',collapse=''),'</tr>'),character(1));HTML(paste0('<div class="table-scroll"><table><thead><tr>',heads,'</tr></thead><tbody>',paste(rows,collapse=''),'</tbody></table></div>'))}
safe_ui<-function(expr)tryCatch(expr,error=function(e)div(class='warning',conditionMessage(e)))
show_result<-function(r,labels=c('第一組','第二組')) show_results(list(r),labels)
show_results<-function(results,labels){
 r<-results[[1]]
 sections<-lapply(results,function(result){
  details<-result_details(result,labels)
  if(length(results)==1L) return(details)
  tags$section(h4(method_name(result$method)),details)
 })
 tagList(div(class='hypothesis',p(hypothesis(r)),p(hypothesis(r,TRUE))),
  table_html(result_frame(results)),
  hint(sprintf('表中 CI 固定為雙側 %.1f%% 差異信賴區間。僅雙尾且使用相同模型時，CI 是否包含 μ₀ 與 α 檢定相對應。',(1-r$alpha)*100)),
  if(length(results)==1L) sections[[1]] else div(class='book-test-comparison',sections))
}
se_df_steps<-function(r){
 n1<-r$a$n
 n2<-r$b$n
 s1<-r$a$sd
 s2<-r$b$sd
 switch(r$method,
  pooled=c(
   sprintf('綜合變異數 sₚ²（式 10-7）= [(n₁ − 1)s₁² + (n₂ − 1)s₂²] ÷ (n₁ + n₂ − 2) = [(%d − 1) × %s + (%d − 1) × %s] ÷ (%d + %d − 2) ≈ %s。',n1,fmt(s1^2,6),n2,fmt(s2^2,6),n1,n2,fmt(r$sp2,6)),
   sprintf('估計變異誤（式 10-8）= sₚ²(1/n₁ + 1/n₂) ≈ %s × (1/%d + 1/%d) ≈ %s。',fmt(r$sp2,6),n1,n2,fmt(r$se^2,6)),
   sprintf('SE（式 10-9）= √估計變異誤 ≈ √%s ≈ %s。',fmt(r$se^2,6),fmt(r$se)),
   sprintf('df（式 10-6）= (n₁ − 1) + (n₂ − 1) = (%d − 1) + (%d − 1) = %d。',n1,n2,r$df)),
  welch={
   v1<-s1^2/n1
   v2<-s2^2/n2
   c(
    sprintf('兩組抽樣變異誤分別為 v₁ = s₁²/n₁ ≈ %s/%d ≈ %s，以及 v₂ = s₂²/n₂ ≈ %s/%d ≈ %s。',fmt(s1^2,6),n1,fmt(v1,6),fmt(s2^2,6),n2,fmt(v2,6)),
    sprintf('估計變異誤（式 10-4）= v₁ + v₂ ≈ %s + %s ≈ %s。',fmt(v1,6),fmt(v2,6),fmt(r$se^2,6)),
    sprintf('SE（式 10-5）= √(v₁ + v₂) ≈ √%s ≈ %s。',fmt(r$se^2,6),fmt(r$se)),
    sprintf('df*（式 10-10）= (v₁ + v₂)² ÷ [v₁²/(n₁ − 1) + v₂²/(n₂ − 1)] ≈ (%s + %s)² ÷ [%s²/(%d − 1) + %s²/(%d − 1)] ≈ %s。',fmt(v1,6),fmt(v2,6),fmt(v1,6),n1,fmt(v2,6),n2,fmt(r$df,4)),
    '中間數值為顯示用近似值。t 分配與 p 值使用完整的 df*。')
  },
  z=sprintf('SE（式 10-3）= √(σ₁²/n₁ + σ₂²/n₂) ≈ √(%s/%d + %s/%d) ≈ %s。標準常態分配無須設定 df。',fmt(r$sigma1^2,6),n1,fmt(r$sigma2^2,6),n2,fmt(r$se)),
  paired=c(
   sprintf('估計變異誤（式 10-13）= (s₁² + s₂² − 2rs₁s₂) / n ≈ (%s² + %s² − 2 × (%s) × %s × %s) / %d ≈ %s。',fmt(s1,6),fmt(s2,6),fmt(r$r,6),fmt(s1,6),fmt(s2,6),n1,fmt(r$se^2,6)),
   sprintf('SE（式 10-14）= √估計變異誤 ≈ √%s ≈ %s。df = n − 1 = %d − 1 = %d。',fmt(r$se^2,6),fmt(r$se),n1,r$df)),
  one=sprintf('SE = s/√n ≈ %s/√%d ≈ %s。df = n − 1 = %d − 1 = %d。',fmt(s1,6),n1,fmt(r$se),n1,r$df))
}
result_details<-function(r,labels){
 tail_label<-switch(r$tail,two='雙尾',left='左尾',right='右尾')
 tagList(
  div(class=if(r$reject)'decision reject' else 'decision',if(r$reject)'拒絕 H₀' else '未能拒絕 H₀'),
  p(sprintf('%s，差異方向為「%s − %s」。觀察差異 = %s，標準誤 SE = %s，',tail_label,labels[1],labels[2],fmt(r$difference),fmt(r$se)),r$distribution,tags$sub('obt',.noWS='before'),sprintf(' = %s，p = %s。',fmt(r$stat),pfmt(r$p))),
  p(if(r$reject)'在指定顯著水準下，有證據支持所設定的對立假設；統計顯著不表示差異很大，也不表示因果關係。' else '資料尚不足以支持所設定的對立假設，不能解釋為已證明兩組相等。'),
  if(r$method=='z')div(class='hypothesis',paste0('已知 σ₁² = ',fmt(r$sigma1^2),'，σ₂² = ',fmt(r$sigma2^2),'。SE = √(σ₁²/n₁ + σ₂²/n₂) = √(',fmt(r$sigma1^2),'/',r$a$n,' + ',fmt(r$sigma2^2),'/',r$b$n,') = ',fmt(r$se),'。輸入的是變異數（原始單位的平方），不是標準差。')),
  tags$details(tags$summary('五步驟與公式代入'),tags$ol(
   tags$li(paste('發展假設：',hypothesis(r),'；',hypothesis(r,TRUE))),
   tags$li(paste0('評估設計：',method_name(r$method),'。',if(r$method=='paired')paste0('n = ',r$a$n,' 對，r = ',fmt(r$r),'。') else paste0('n₁ = ',r$a$n,if(!is.null(r$b))paste0('，n₂ = ',r$b$n) else '', '。'))),
   tags$li(paste0('設定 α = ',r$alpha,'；',tail_label,'；',r$distribution,' 分配',if(is.finite(r$df))paste0('，df = ',fmt(r$df,3)) else '', '。'),tags$ul(lapply(se_df_steps(r),tags$li))),
   tags$li(paste0('檢定量 = (差異 − μ₀) / SE = (',fmt(r$difference),' − ',fmt(r$delta0),') / ',fmt(r$se),' = ',fmt(r$stat),'。')),
   tags$li(paste0('比較 p = ',pfmt(r$p),' 與 α = ',r$alpha,'，',if(r$reject)'拒絕 H₀。' else '未能拒絕 H₀。')))),diagrams(r),mean_code(r))
}
book_variance_result<-function(x,y,alpha,paired=FALSE){
 if(paired){
  complete<-is.finite(x)&is.finite(y)
  x<-x[complete];y<-y[complete]
 }
 lev<-levene_raw(x,y)
 bf<-levene_raw(x,y,TRUE)
 p_values<-c(lev$p,bf$p)
 decisions<-ifelse(is.na(p_values),'無法估計',
  if(paired)'僅供對照' else ifelse(p_values<alpha,'拒絕 H₀','未能拒絕 H₀'))
 tags$section(
  h3('變異數同質性檢定'),
  p(sprintf('H₀：兩組母體變異數相等（σ₁² = σ₂²）。顯著水準 α = %s。',format(alpha,trim=TRUE))),
  table_html(data.frame(方法=c('Levene（平均數法）','Brown–Forsythe（中位數法）'),
   W=fmt(c(lev$W,bf$W)),df1=c(lev$df1,bf$df1),df2=c(lev$df2,bf$df2),
   p值=ifelse(is.na(p_values),'—',pfmt(p_values)),決策=decisions)),
  if(paired)hint('這個範例的市區與郊區資料來自同一批受試者。表中的 W 與 p 值按獨立樣本算法列出，僅供對照，不能作為配對資料的變異數同質性判定。')
  else hint('W 以右尾 F 分配求 p 值。未能拒絕 H₀ 表示目前資料不足以判定兩組母體變異數不同。'))
}
variance_lesson<-function(x,y){
 alpha<-.05
 city_dev<-abs(x-mean(x))
 suburb_dev<-abs(y-mean(y))
 lev<-levene_raw(x,y)
 bf<-levene_raw(x,y,TRUE)
 overall_dev<-mean(c(city_dev,suburb_dev))
 between<-length(x)*(mean(city_dev)-overall_dev)^2+length(y)*(mean(suburb_dev)-overall_dev)^2
 city_sq<-(city_dev-mean(city_dev))^2
 suburb_sq<-(suburb_dev-mean(suburb_dev))^2
 within<-sum(city_sq)+sum(suburb_sq)
 group_headers<-function()list(
  tags$th('原始值 X',scope='col'),
  tags$th(HTML('絕對離差 |X − X̄|'),scope='col'),
  tags$th(HTML('平方離差 (Δ<sub>ij</sub> − Δ̄<sub>i</sub>)<sup>2</sup>'),scope='col'))
 cells<-function(values)lapply(values,tags$td)
 summary_row<-function(label,values)tags$tr(tags$th(label,scope='row'),cells(values))
 worked_table<-div(class='table-scroll levene-worked-table',tags$table(
  tags$thead(
   tags$tr(tags$th('觀測',rowspan=2,scope='col'),tags$th('市區',colspan=3,scope='colgroup'),tags$th('郊區',colspan=3,scope='colgroup')),
   tags$tr(group_headers(),group_headers())),
  tags$tbody(lapply(seq_along(x),function(i)tags$tr(
   tags$th(i,scope='row'),cells(c(x[i],fmt(city_dev[i],2),fmt(city_sq[i],3),y[i],fmt(suburb_dev[i],2),fmt(suburb_sq[i],3)))))),
  tags$tfoot(
   summary_row('總和',c(sum(x),fmt(sum(city_dev),2),fmt(sum(city_sq),3),sum(y),fmt(sum(suburb_dev),2),fmt(sum(suburb_sq),3))),
   summary_row('平均數',c(fmt(mean(x),2),fmt(mean(city_dev)), '—',fmt(mean(y),2),fmt(mean(suburb_dev)), '—')),
   summary_row('樣本變異數',c(fmt(var(x)), '—', '—',fmt(var(y)), '—', '—')))))
 tagList(
  card(h2('變異數同質假設'),
   p('獨立樣本 t 檢定用來比較不同母體的平均數。平均數描述分配的位置，變異數描述觀測值在平均數附近的離散程度。以 Uber 資料為例，市區和郊區的平均搭車次數可以不同，兩組各自的搭車次數也可能有不同程度的分散。'),
   p('等變異數 Student t 檢定假設兩組的母體變異數相等，因而合併兩組的樣本變異數來估計共同變異數。Welch t 檢定分別用兩組的變異數估計平均數差的標準誤，並調整自由度。Levene 檢定可以提供離散程度是否有差異的證據，研究者仍可依研究設計直接選用 Welch。')),
  card(h2('Levene 檢定原理'),
   p('設 N 筆獨立觀測分成 k 組，第 i 組有 nᵢ 筆資料。問題是這 k 組的母體變異數是否相等。'),
   div(class='hypothesis',p('H₀：σ₁² = σ₂² = ⋯ = σₖ²'),p('H₁：至少有一組的母體變異數與另一組不同。')),
   h3('先把觀測值轉成組內絕對離差'),
   p('對第 i 組的第 j 筆觀測 Xᵢⱼ，先減去該組平均數 X̄ᵢ，再取絕對值。取絕對值後，高於和低於組平均數的離差都以正的距離計入。某組資料越分散，它的平均絕對離差通常越大。'),
   div(class='hypothesis',HTML('Δ<sub>ij</sub> = |X<sub>ij</sub> − X̄<sub>i</sub>|　（式 10-19）')),
   h3('比較絕對離差的組間與組內變異'),
   p('把所有 Δ 分數當作反應變數，依原組別做單因子變異數分析。組間平方和衡量各組的平均絕對離差偏離全體平均絕對離差的程度，並用各組樣本數加權。組內平方和衡量每筆絕對離差偏離其組平均絕對離差的程度。'),
   div(class='hypothesis',
    p(HTML('SS<sub>組間</sub> = Σ<sub>i</sub> n<sub>i</sub>(Δ̄<sub>i</sub> − Δ̄)<sup>2</sup>')),
    p(HTML('SS<sub>組內</sub> = Σ<sub>i</sub>Σ<sub>j</sub>(Δ<sub>ij</sub> − Δ̄<sub>i</sub>)<sup>2</sup>')),
    p(HTML('W = [SS<sub>組間</sub> / (k − 1)] ÷ [SS<sub>組內</sub> / (N − k)]　（式 10-20）'))),
   h3('用右尾 F 分配作決策'),
   p('W 越大，表示各組平均絕對離差的差距相對於組內波動越大。在 H₀ 下，以自由度為 (k − 1, N − k) 的 F 分配求右尾機率 P(F ≥ W)。若 p < α，拒絕 H₀。有兩組時，可判定兩組母體變異數有差異。有三組以上時，整體檢定表示至少一組有差異。'),
   p('原始 Levene 檢定以組平均數為中心。若資料含離群值，可用 Brown–Forsythe 的中位數版本，讓組內中心較不容易受極端觀測值影響。')),
  card(h2('表 10.7 Uber 搭車次數'),
   p(sprintf('第 10 章範例 10.25 的資料。市區與郊區各有 %d 位不同上班族，資料為每週搭車次數。',length(x))),
   p(sprintf('市區平均數為 %.2f，郊區平均數為 %.2f。第一筆的絕對離差分別是 |%g − %.2f| = %.2f 和 |%g − %.2f| = %.2f。',mean(x),mean(y),x[1],mean(x),city_dev[1],y[1],mean(y),suburb_dev[1])),
   worked_table,
   hint('逐筆平方離差顯示到小數第三位，總和與 W 以完整數值計算。市區和郊區並列供對照。'),
   p(sprintf('兩組的平均絕對離差分別為 %.2f ÷ %d = %.4f 與 %.2f ÷ %d = %.4f。合併 %d 筆絕對離差，得到全體平均絕對離差 %.5f。',sum(city_dev),length(x),mean(city_dev),sum(suburb_dev),length(y),mean(suburb_dev),length(x)+length(y),overall_dev)),
   p(sprintf('以各組平均絕對離差與全體平均的差距求得組間平方和 %.6f，再以每筆絕對離差與其組平均的差距求得組內平方和 %.5f。',between,within)),
   p(sprintf('本例有 %d 組、%d 筆觀測，所以組間與組內的自由度分別為 %d 與 %d。兩個平方和各除以其自由度後，即為組間均方與組內均方。',2,length(x)+length(y),lev$df1,lev$df2)),
   h3('把表內數值代入 W'),
   div(class='hypothesis levene-substitution',
    p(sprintf('組間均方 = [%d × (%.4f − %.5f)² + %d × (%.4f − %.5f)²] ÷ (2 − 1) = %.6f',
     length(x),mean(city_dev),overall_dev,length(y),mean(suburb_dev),overall_dev,between/lev$df1)),
    p(sprintf('組內均方 = (%.5f + %.5f) ÷ (%d − 2) = %.6f',
     sum(city_sq),sum(suburb_sq),length(x)+length(y),within/lev$df2)),
    p(strong(sprintf('W = %.6f ÷ %.6f = %.4f',between/lev$df1,within/lev$df2,lev$W)))),
   h3('R 與 Python 結果'),
   table_html(data.frame(方法=c('Levene（平均數）','Brown–Forsythe（中位數）'),W=fmt(c(lev$W,bf$W)),df1=c(lev$df1,bf$df1),df2=c(lev$df2,bf$df2),p值=pfmt(c(lev$p,bf$p)))),
   p(sprintf('Levene 的 p = %.4f，大於 α = %.2f，因此未能拒絕 H₀。這組樣本沒有提供足夠證據判定市區與郊區的母體變異數不同。',lev$p,alpha)),
   a(href='https://hawjeng.github.io/mean-difference-lab/downloads/Ch10p266t10.7.xlsx',download=NA,'下載表 10.7 的 Excel 資料')),
  card(h2('重現檢定'),
   p('R 對絕對離差執行單因子變異數分析。Python 呼叫 scipy.stats.levene，並用 center 指定組內中心。'),
   p('可修改左側語法，例如更改 x、y 或 alpha，再按執行。右側顯示本次結果，下載會保存目前的語法。'),
   syntax_cards(variance_code(x,y,alpha,show_console=TRUE,editable=TRUE))))
}
example_choices<-c('Uber 搭車：獨立樣本 Z／Student／Welch'='uber','研究生年齡：獨立樣本比較'='age','Uber 搭車：同八人的配對 t'='paired','變異數同質檢驗：Levene 與 Brown–Forsythe'='levene')
ui<-fluidPage(tags$head(tags$title('平均數差異檢定｜邱皓政統計互動教材'),tags$link(rel='stylesheet',href='style.css?v=levene-worked-table'),tags$script(src='downloads.js')),
 tags$head(tags$link(rel='stylesheet',href='https://hawjeng.github.io/assets/lab-return.css')),
 div(class='app-top',a(href='https://hawjeng.github.io/resources.html#statistics-apps',class='lab-return','← 返回教學與專案'),a(href='https://hawjeng.github.io/statistical-inference-lab/','區間估計與假設檢定'),a(href='https://github.com/Hawjeng/mean-difference-lab',target='_blank',rel='noopener','GitHub 原始碼')),
 div(class='app-title',p(class='eyebrow','STATISTICS LAB · COMPARING TWO MEANS'),h1('平均數差異檢定'),p('先辨識研究設計，再看標準誤、拒絕域與尾機率。')),
 tabsetPanel(id='main_tab',selected='原理與流程',
  tabPanel('原理與流程',includeHTML('www/lesson.html')),
  tabPanel('變異數同質性檢定',variance_lesson(book$uber$a,book$uber$b)),
  tabPanel('課本範例',card(div(class='book-setup',h3('從各節資料開始'),
   div(class='book-primary',
    selectInput('example','範例主題',example_choices),
    conditionalPanel("input.example != 'paired' && input.example != 'levene'",selectInput('bm','方法',c(methods[1],'獨立樣本 t'='t'),selected='t'))),
   div(class='book-settings',
    numericInput('ba','顯著水準 α',.05,min=.001,max=.2,step=.005),
    selectInput('bt','檢定方向',tails),
    numericInput('bd','虛無假設差異 μ₀',0,step=.1)),
   conditionalPanel("input.example != 'paired' && input.example != 'levene' && input.bm == 'z'",
    div(class='book-known-variances',numericInput('bs1','第一組已知母體變異數 σ₁²',2,min=0),numericInput('bs2','第二組已知母體變異數 σ₂²',2,min=0)),
    hint('直接輸入變異數。例如 σ=2 時，這裡應輸入 σ²=4。兩組變異數可以不同。'))),
   uiOutput('book_question'),uiOutput('book_result'),tags$details(tags$summary('原始數據與試算表'),tableOutput('book_raw'),uiOutput('book_links')))),
  tabPanel('調查研究',card(h3('兩組平均數差異'),p('713 筆調查資料，以分組摘要在瀏覽器內計算。每次只比較兩個互斥群組。'),
   div(class='survey-selectors',selectInput('group','分組方式',setNames(names(survey$groups),vapply(survey$groups,function(g)g$label,character(1)))),selectInput('variable','分析變數',setNames(names(survey$variables),vapply(survey$variables,function(v)v$label,character(1))),selected='B1'),selectInput('g1','第一組',survey$groups$zodiac$categories,selected='水瓶座'),selectInput('g2','第二組',survey$groups$zodiac$categories,selected='雙魚座')),
   div(class='book-controls',selectInput('sm','檢定方法',methods[1:3],selected='pooled'),numericInput('sa','顯著水準 α',.05,min=.001,max=.2,step=.005),selectInput('st','檢定方向',tails),numericInput('sd0','假設差異 μ₀',0,step=.1)),
   conditionalPanel("input.sm == 'z'",div(class='book-controls',numericInput('sv1','第一組已知母體變異數 σ₁²',NA,min=0),numericInput('sv2','第二組已知母體變異數 σ₂²',NA,min=0)),hint('請由題目、外部資料或研究設定給定母體變異數。此處不會把樣本 s² 自動當成已知 σ²；這兩個輸入只用於目前所選變數。')),
   uiOutput('survey_info'),
   div(class='survey-descriptives',tableOutput('survey_summary'),uiOutput('survey_ci')),
   uiOutput('survey_result'),
   conditionalPanel("input.sm != 'z'",tags$details(tags$summary('檢視其餘變數與多重比較'),p('此表固定檢定 μ₀=0；方向、α 與方法沿用上方設定。Holm 校正將這 12 個變數視為同一檢定家族。'),tags$details(tags$summary('什麼是 Holm 校正？如何判讀？'),p('同時檢定多個變數時，碰巧出現顯著結果的機會增加。Holm 校正控制整組比較中「至少一次誤拒真實 H₀」的機率（家族型第一類錯誤率，FWER）不超過設定的 α。'),p('作法：先將 12 個原始 p 值由小到大排序，依序比較 α/12、α/11、…、α；遇到第一個未達門檻的檢定就停止拒絕，其後皆不拒絕。此表已換算成調整後的 Holm_p，直接與上方 α 比較即可。'),p('例如三個原始 p 值為 .01、.03、.04，Holm 調整後為 .03、.06、.06；在 α=.05 下，只有第一個顯著。'),p('p 是單項檢定的原始 p 值；Holm_p 是考慮這 12 次比較後的調整 p 值。校正範圍不包含另外嘗試的其他組別或方向。'),a(href='https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html',target='_blank',rel='noopener','方法與定義：R 的 p.adjust 文件（Holm, 1979）')),uiOutput('all_variables'),actionButton('export_results','下載比較結果 CSV',class='btn-primary'))),
   conditionalPanel("input.sm == 'z'",hint('各變數的已知母體變異數可能不同，因此 Z 檢定逐一分析目前變數，不將同一組 σ² 套用到所有變數。')),
   tags$details(tags$summary('資料處理與解讀限制'),includeHTML('www/data-notes.html')))),
  tabPanel('習作詳解',card(h3('課後習作：先作答，再展開解答'),p('以課本題意與完整精度重算。預設 α=.05，方向由題目決定。'),
   uiOutput('exercises'),actionButton('answers_download','下載習作詳解 HTML',class='btn-primary'))),
  tabPanel('自行輸入',card(h3('調整摘要數據，觀察檢定圖'),div(class='manual-method',selectInput('mm','檢定方式',methods,selected='pooled')),
   div(class='manual-data',numericInput('n1','第一組 n₁',8,min=2,step=1),numericInput('m1','第一組平均數',3),numericInput('s1','第一組樣本 s₁',sqrt(16/7),min=0),numericInput('n2','第二組 n₂',8,min=2,step=1),numericInput('m2','第二組平均數',4.25),numericInput('s2','第二組樣本 s₂',sqrt(7.5/7),min=0)),
   div(class='manual-settings',conditionalPanel("input.mm == 'z'",div(class='manual-variances',numericInput('variance1','第一組已知母體變異數 σ₁²',2,min=0),numericInput('variance2','第二組已知母體變異數 σ₂²',2,min=0))),
    conditionalPanel("input.mm == 'paired'",numericInput('rho','配對相關 r',.912870929,min=-1,max=1,step=.05)),
    numericInput('ma','顯著水準 α',.05,min=.001,max=.2,step=.005),selectInput('mt','檢定方向',tails),numericInput('md','虛無差異 μ₀',0,step=.1)),
   conditionalPanel("input.mm == 'z'",hint('直接輸入已知 σ²，不需要先開根號；Z 檢定與上方樣本標準差 s₁、s₂ 無關。')),
   conditionalPanel("input.mm == 'paired'",hint('配對相關 r 須由同一批完整配對資料估計。')),uiOutput('manual_result'))),
  tabPanel('R 與 Python 語法',h2('R 與 Python 語法'),
   div(class='syntax-layout',
    tags$details(class='lab-card syntax-settings',open=NA,tags$summary('分析設定'),selectInput('syntax_source','語法來源',c('課本範例'='book','調查研究'='survey')),
     p(class='hint','程式碼依目前的檢定設定產生。Python 需安裝 SciPy。')),
    div(conditionalPanel("input.syntax_source === 'book'",uiOutput('book_code')),
     conditionalPanel("input.syntax_source === 'survey'",uiOutput('survey_code'))))),
  tabPanel('下載與來源',includeHTML('www/sources.html'))))

server<-function(input,output,session){
 observeEvent(input$group,{cats<-unlist(survey$groups[[input$group]]$categories);updateSelectInput(session,'g1',choices=cats,selected=cats[1]);updateSelectInput(session,'g2',choices=cats,selected=cats[2])})
 observeEvent(input$example,{updateSelectInput(session,'bm',selected='t');val<-if(input$example=='age')4 else 2;updateNumericInput(session,'bs1',value=val);updateNumericInput(session,'bs2',value=val)})
 current_book<-reactive({key<-if(input$example=='age')'age' else 'uber';book[[key]]})
 book_tests<-reactive({
  x<-current_book()
  method<-if(input$example=='paired')'paired' else req(input$bm)
  selected<-if(method=='t')c('pooled','welch') else method
  lapply(selected,function(m){
   test_raw(x$a,x$b,method=m,delta0=input$bd,alpha=input$ba,tail=input$bt,
    sigma1=if(m=='z')variance_sigma(input$bs1) else NA,
    sigma2=if(m=='z')variance_sigma(input$bs2) else NA)
  })
 })
 output$book_code<-renderUI({safe_ui({
  x<-current_book()
  code<-if(input$example=='levene'){
   syntax_cards(variance_code(x$a,x$b,input$ba,show_console=TRUE))
  }else{
   results<-book_tests()
   lapply(results,function(r){
    tagList(if(length(results)>1L)h3(method_name(r$method)),syntax_cards(mean_code(r,show_console=TRUE)))
   })
  }
  tagList(p(names(example_choices)[match(input$example,example_choices)]),code)
 })})
 output$survey_code<-renderUI({safe_ui({
  g<-current_groups()
  tagList(p(g$v$label,'｜',input$g1,'−',input$g2),
   syntax_cards(mean_code(survey_test(),show_console=TRUE)))
 })})
 output$book_question<-renderUI({p(switch(input$example,uber='市區與郊區各 8 位不同上班族的每週 Uber 次數。第一組為市區，第二組為郊區。Z 示範假定兩組母體變異數皆為 2（σ=√2）。',age='管理研究生與心理研究生各 25 筆年齡。原始欄位並列不代表配對，這裡採獨立樣本。Z 示範假定兩組 σ=2。',paired='相同八位上班族分別在市區與郊區工作時的搭車次數，依原始資料逐列配對；差異為市區 − 郊區。',levene='以表 10.7 的兩組 Uber 次數檢驗變異數。Levene 使用平均數，Brown–Forsythe 使用中位數。'))})
 output$book_raw<-renderTable({x<-current_book();data.frame(序=seq_along(x$a),第一組=x$a,第二組=x$b)},digits=4)
 output$book_links<-renderUI({n<-if(input$example=='age')'Ch10p245age.xlsx' else if(input$example=='levene')'Ch10p266t10.7.xlsx' else 'Ch10p248ex10.1-10.4.xlsx';a(href=paste0('https://hawjeng.github.io/mean-difference-lab/downloads/',n),download=NA,'下載對應 Excel 原檔')})
 output$book_result<-renderUI({safe_ui({x<-current_book();labels<-if(input$example=='age')c('管理研究生','心理研究生') else c('市區','郊區');
  variance_result<-book_variance_result(x$a,x$b,input$ba,paired=input$example=='paired')
  if(input$example=='levene'){
   tagList(variance_result,variance_code(x$a,x$b,input$ba))
  }else{
   results<-book_tests()
   tagList(show_results(results,labels),
    if(length(results)>1L)hint('Welch 自由度保留小數。Excel 原檔取整或先四捨五入統計量時，p 值會略有不同。'),
    variance_result)
  }
 })})
 current_groups<-reactive({req(input$g1,input$g2,input$variable);validate(need(input$g1!=input$g2,'請選擇兩個不同群組。'));v<-survey$variables[[input$variable]];list(a=v$groups[[input$group]][[input$g1]],b=v$groups[[input$group]][[input$g2]],v=v)})
 output$survey_info<-renderUI({g<-current_groups();req(g$a,g$b);tagList(hint(paste('變數：',g$v$label,'；單位：',g$v$unit)),p('比較方向：',input$g1,' − ',input$g2,'。缺失值依目前分組與變數逐項排除，0 保留。'))})
 output$survey_summary<-renderTable({g<-current_groups();req(g$a,g$b)
  sigma<-function(v)if(input$sm=='z')tryCatch(variance_sigma(v),error=function(e)NA_real_) else NA_real_
  ci<-rbind(mean_ci(g$a,input$sa,if(input$sm=='z')'z' else 't',sigma(input$sv1)),mean_ci(g$b,input$sa,if(input$sm=='z')'z' else 't',sigma(input$sv2)))
  out<-data.frame(組別=c(input$g1,input$g2),分組人數=c(g$a$total,g$b$total),有效n=c(g$a$n,g$b$n),缺失=c(g$a$missing,g$b$missing),平均數=c(g$a$mean,g$b$mean),標準差=c(g$a$sd,g$b$sd),中位數=c(g$a$median,g$b$median))
  level<-paste0(format((1-input$sa)*100,trim=TRUE),'% CI ')
  out[[paste0(level,'LL')]]<-ci[,'LL'];out[[paste0(level,'UL')]]<-ci[,'UL'];out
 },digits=4)
 survey_test<-reactive({g<-current_groups();req(g$a,g$b);test_summary(g$a,g$b,method=input$sm,alpha=input$sa,tail=input$st,delta0=input$sd0,sigma1=if(input$sm=='z')variance_sigma(input$sv1) else NA,sigma2=if(input$sm=='z')variance_sigma(input$sv2) else NA)})
 output$survey_ci<-renderUI({safe_ui({g<-current_groups();req(g$a,g$b);if(min(g$a$n,g$b$n)<2)stop('每組需至少兩筆有效資料。');HTML(mean_ci_svg(g$a,g$b,c(input$g1,input$g2),input$sa,method=if(input$sm=='z')'z' else 't',sigma1=if(input$sm=='z')variance_sigma(input$sv1) else NA,sigma2=if(input$sm=='z')variance_sigma(input$sv2) else NA))})})
 output$survey_result<-renderUI({safe_ui({
  r<-survey_test();g<-current_groups();lev<-levene_summary(g$a,g$b);bf<-levene_summary(g$a,g$b,'medianAbs')
  lev_table<-data.frame(方法=c('Levene','Brown–Forsythe'),W=fmt(c(lev$W,bf$W)),p值=pfmt(c(lev$p,bf$p)))
  tagList(show_result(r,c(input$g1,input$g2)),tags$details(tags$summary('變異數同質性參考'),table_html(lev_table)),div(class='warning','星座、性別、手機與方案不是隨機分派。結果是群組關聯，不是因果證據。偏態、離群值及小組樣本數仍會影響推論。'))
 })})
 all_results<-reactive({req(input$g1!=input$g2);keys<-names(survey$variables);out<-lapply(keys,function(k){v<-survey$variables[[k]];a<-v$groups[[input$group]][[input$g1]];b<-v$groups[[input$group]][[input$g2]];if(is.null(a)||is.null(b))return(NULL);tryCatch({r<-test_summary(a,b,method=input$sm,alpha=input$sa,tail=input$st);data.frame(變數=v$label,n1=a$n,n2=b$n,差異=r$difference,t=r$stat,df=r$df,臨界值=critical_label(r),p=r$p)},error=function(e)data.frame(變數=v$label,n1=a$n,n2=b$n,差異=NA,t=NA,df=NA,臨界值=NA_character_,p=NA))});a<-do.call(rbind,out);a$Holm_p<-p.adjust(a$p,'holm',n=length(keys));a})
 output$all_variables<-renderUI({a<-all_results();a$差異<-fmt(a$差異);a$t<-fmt(a$t);a$df<-fmt(a$df,3);a$臨界值[is.na(a$臨界值)]<-'—';a$p<-pfmt(a$p);a$Holm_p<-pfmt(a$Holm_p);names(a)[match(c('差異','t','臨界值'),names(a))]<-c('平均數差','檢定量 t_obt','臨界值 t_cv');table_html(a)})
 observeEvent(input$export_results,{txt<-paste(capture.output(write.csv(all_results(),row.names=FALSE,na='')),collapse='\n');session$sendCustomMessage('download-file',list(content=paste0('\ufeff',txt),name='平均數差異比較.csv',mime='text/csv;charset=utf-8'))})
 output$manual_result<-renderUI({safe_ui({validate(need(input$n1==floor(input$n1)&&input$n2==floor(input$n2),'樣本數必須是整數。'));r<-test_summary(list(n=input$n1,mean=input$m1,sd=input$s1),list(n=input$n2,mean=input$m2,sd=input$s2),method=input$mm,alpha=input$ma,tail=input$mt,delta0=input$md,sigma1=if(input$mm=='z')variance_sigma(input$variance1) else NA,sigma2=if(input$mm=='z')variance_sigma(input$variance2) else NA,r=input$rho);show_result(r)})})
 exercises_ui<-function(){
  a<-list(n=36,mean=135,sd=16);b<-list(n=36,mean=127,sd=16)
  i<-test_summary(a,b,'pooled',tail='right');p<-test_summary(a,b,'paired',r=.8,tail='right');z<-test_summary(a,b,'z',sigma1=16,sigma2=16,tail='right')
  ta<-list(n=25,mean=10,sd=5);tb<-list(n=25,mean=0,sd=20);t1<-test_summary(ta,tb,'pooled',tail='right');t2<-test_summary(ta,tb,'welch',tail='right')
  x<-book$papers$a;y<-book$papers$b
  p1<-test_raw(c(x,y),method='one',delta0=4.5);p2<-test_raw(x,method='one',delta0=4.5);p3<-test_raw(y,method='one',delta0=4.5);p4<-test_raw(x,y,method='pooled');p5<-test_raw(x,y,method='welch');p6<-test_raw(x,y,method='paired')
  tagList(
   tags$details(tags$summary('習作一：世代智力差異與父子配對'),p('兩世代各 36 名，平均數 135 與 127，樣本標準差均 16；檢定新世代是否較高，採右尾 α=.05。'),
    tags$ol(tags$li('獨立設計：SE = √(16²/36＋16²/36) = 3.7712。樣本標準差估計母體時，使用 t，df=70。'),tags$li(sprintf('t=%s，右尾 p=%s，拒絕 H₀。',fmt(i$stat),pfmt(i$p))),tags$li(sprintf('36 對父子，r=.8：SE=√[(16²＋16²−2×.8×16×16)/36]=%s，df=35。',fmt(p$se))),tags$li(sprintf('配對 t=%s，右尾 p=%s，拒絕 H₀。',fmt(p$stat),pfmt(p$p))),tags$li('正相關配對可降低差異的標準誤，必須依實際抽樣設計選擇方法，不能為了顯著而改設計。')),
    table_html(result_frame(list(i,p,z))),hint('表中 Z 是額外的大樣本／已知 σ 教學對照：只有將 16 視為已知母體 σ，Z 才是已知變異數的檢定；題目若僅給樣本 s，主要答案採 t。'),diagrams(i)),
   tags$details(tags$summary('習作二：補習與成績，等變異數或 Welch？'),p('有／無補習各 25 人，平均數相差 10 分，樣本標準差分別為 5 與 20。問題「是否提高」採右尾 α=.05。'),
    tags$ol(tags$li('第一組 − 第二組 = 10。為計算差異，可把第二組平均數平移為 0；這不宣稱實際平均分數為 0。'),tags$li(sprintf('等變異數：sₚ²=(24×25＋24×400)/48=212.5；SE=√17=%s；df=48。',fmt(t1$se))),tags$li(sprintf('t=%s，右尾 p=%s，拒絕 H₀。',fmt(t1$stat),pfmt(t1$p))),tags$li(sprintf('Welch：SE 仍為 %s；df=%s；右尾 p=%s，拒絕 H₀。',fmt(t2$se),fmt(t2$df),pfmt(t2$p))),tags$li('兩組樣本數相同，因此這一題兩種 SE 相同；Welch 的自由度較小。觀察研究不能單靠差異檢定證明補習造成成績提高。')),table_html(result_frame(list(t1,t2))),diagrams(t2)),
   tags$details(tags$summary('習作三：女性學者論文篇數，單樣本、獨立或配對？'),p('無小孩：7,7,7,4,8,9,10,6；有小孩：3,7,8,0,4,6,8,2。各 8 名，全體平均 6 篇。各題使用雙尾 α=.05。'),
    tags$ol(tags$li(sprintf('全體 vs 4.5：n=16，M=6，s=%s；SE=%s；t(15)=%s，p=%s，拒絕 H₀。',fmt(p1$a$sd),fmt(p1$se),fmt(p1$stat),pfmt(p1$p))),tags$li(sprintf('無小孩 vs 4.5：t(7)=%s，p=%s，拒絕 H₀；有小孩 vs 4.5：t(7)=%s，p=%s，未能拒絕 H₀。',fmt(p2$stat),pfmt(p2$p),fmt(p3$stat),pfmt(p3$p))),tags$li(sprintf('兩獨立組：差異=2.5。等變異數 t(14)=%s，p=%s；Welch df=%s，p=%s，兩者皆未能拒絕 H₀。',fmt(p4$stat),pfmt(p4$p),fmt(p5$df),pfmt(p5$p))),tags$li(sprintf('如果為同八位學者前後測：r=%s，sD=2，SE=%s，t(7)=%s，p=%s，拒絕 H₀。',fmt(p6$r),fmt(p6$se),fmt(p6$stat),pfmt(p6$p))),tags$li('前兩題檢定各組母體平均數是否等於 4.5，第三題檢定兩獨立母體平均數差異，第四題檢定成對差異的平均數。配對資料依原列序，不得任意重排。')),
    table_html(cbind(檢定問題=c('全體 vs 4.5','無小孩 vs 4.5','有小孩 vs 4.5','無小孩 − 有小孩','無小孩 − 有小孩','同人前測 − 後測'),result_frame(list(p1,p2,p3,p4,p5,p6)))),hint('前三列估計值是各組平均數 M，CI 估計 μ；後三列估計值與 CI 是兩組／配對的平均差異。各題逐題 α=.05，並未把所有小題視為同一檢定家族。若研究中同時作多項推論，須另規劃多重比較。'),diagrams(p6),a(href='https://hawjeng.github.io/mean-difference-lab/downloads/Ch10p274exercise10.3.xlsx',download=NA,'下載習作三 Excel 原檔')))
 }
 output$exercises<-renderUI(exercises_ui())
 observeEvent(input$answers_download,{content<-paste0('<!doctype html><html lang="zh-Hant"><meta charset="utf-8"><title>平均數差異檢定習作詳解</title><style>body{font:16px/1.8 Arial,sans-serif;max-width:1100px;margin:30px auto;padding:20px}table{border-collapse:collapse}td,th{padding:8px;border-bottom:1px solid #ddd}details{margin:20px 0}svg{max-width:550px}details>summary{font-weight:bold}</style><h1>平均數差異檢定習作詳解</h1>',as.character(exercises_ui()),'</html>');content<-gsub('<details>','<details open>',content,fixed=TRUE);session$sendCustomMessage('download-file',list(content=content,name='平均數差異檢定習作詳解.html',mime='text/html;charset=utf-8'))})
}
shinyApp(ui,server)
