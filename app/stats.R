# Base-R statistical engine. Delta always means group 1 minus group 2.
fmt<-function(x,d=4)ifelse(is.finite(x),formatC(x,digits=d,format='f'),'—')
pfmt<-function(p)ifelse(p<.0001,'< .0001',fmt(p))
esc<-function(x){x<-gsub('&','&amp;',as.character(x),fixed=TRUE);x<-gsub('<','&lt;',x,fixed=TRUE);gsub('>','&gt;',x,fixed=TRUE)}
variance_sigma<-function(v){if(length(v)!=1||!is.finite(v)||v<0)stop('請輸入有效的非負母體變異數 σ²；不是母體標準差 σ。');sqrt(v)}
summarize<-function(x){x<-x[is.finite(x)];list(n=length(x),mean=mean(x),sd=sd(x),median=median(x),q1=unname(quantile(x,.25)),q3=unname(quantile(x,.75)),min=min(x),max=max(x))}
test_summary<-function(a,b=NULL,method='welch',delta0=0,alpha=.05,tail='two',sigma1=NA,sigma2=NA,r=NA){
 stopifnot(is.finite(alpha),alpha>0,alpha<1,tail%in%c('two','left','right'),method%in%c('z','pooled','welch','paired','one'))
 if(a$n<2||!is.finite(a$sd)||a$sd<0)stop('第一組至少需要兩個有效觀察值與非負標準差。')
 if(method!='one'&&(is.null(b)||b$n<2||!is.finite(b$sd)||b$sd<0))stop('第二組至少需要兩個有效觀察值與非負標準差。')
 difference<-if(method=='one')a$mean else a$mean-b$mean
 df<-NA_real_;sp2<-NA_real_
 if(method=='z'){
  if(any(!is.finite(c(sigma1,sigma2)))||any(c(sigma1,sigma2)<0))stop('Z 檢定須給定已知母體標準差。')
  se<-sqrt(sigma1^2/a$n+sigma2^2/b$n)
 }else if(method=='one'){se<-a$sd/sqrt(a$n);df<-a$n-1
 }else if(method=='paired'){
  if(a$n!=b$n||!is.finite(r)||abs(r)>1)stop('配對設計需有相同配對數及 −1 至 1 的相關係數。')
  se<-sqrt(max(0,a$sd^2+b$sd^2-2*r*a$sd*b$sd)/a$n);df<-a$n-1
 }else if(method=='pooled'){
  df<-a$n+b$n-2;sp2<-((a$n-1)*a$sd^2+(b$n-1)*b$sd^2)/df;se<-sqrt(sp2*(1/a$n+1/b$n))
 }else{
  v1<-a$sd^2/a$n;v2<-b$sd^2/b$n;se<-sqrt(v1+v2);df<-(v1+v2)^2/(v1^2/(a$n-1)+v2^2/(b$n-1))
 }
 if(!is.finite(se)||se<=0)stop('標準誤為 0 或無法估計，不能套用一般 Z／t 檢定。')
 stat<-(difference-delta0)/se
 cdf<-if(method=='z')pnorm else function(x)pt(x,df)
 p<-if(tail=='two')2*cdf(-abs(stat)) else if(tail=='left')cdf(stat) else cdf(-stat)
 critical<-if(method=='z')qnorm(1-alpha/ifelse(tail=='two',2,1)) else qt(1-alpha/ifelse(tail=='two',2,1),df)
 ci_cv<-if(method=='z')qnorm(1-alpha/2) else qt(1-alpha/2,df)
 list(method=method,distribution=if(method=='z')'z' else 't',a=a,b=b,difference=difference,delta0=delta0,se=se,df=df,sp2=sp2,stat=stat,p=p,alpha=alpha,tail=tail,critical=critical,lower=difference-ci_cv*se,upper=difference+ci_cv*se,reject=p<alpha,r=r,sigma1=sigma1,sigma2=sigma2)
}
test_raw<-function(x,y=NULL,method='welch',...){
 if(method=='paired'){ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok];r<-if(sd(x)>0&&sd(y)>0)cor(x,y) else 0;test_summary(summarize(x),summarize(y),method=method,r=r,...)}else test_summary(summarize(x),if(!is.null(y))summarize(y),method=method,...)
}
levene_summary<-function(a,b,center='meanAbs'){
 z1<-a[[center]];z2<-b[[center]];grand<-(a$n*z1$mean+b$n*z2$mean)/(a$n+b$n)
 ssb<-a$n*(z1$mean-grand)^2+b$n*(z2$mean-grand)^2;ssw<-(a$n-1)*z1$sd^2+(b$n-1)*z2$sd^2
 if(ssw<=0)return(list(W=NA,p=NA,df1=1,df2=a$n+b$n-2))
 W<-ssb/(ssw/(a$n+b$n-2));list(W=W,p=pf(W,1,a$n+b$n-2,lower.tail=FALSE),df1=1,df2=a$n+b$n-2)
}
levene_raw<-function(x,y,median_center=FALSE){f<-if(median_center)median else mean;a<-summarize(x);b<-summarize(y);a$meanAbs<-summarize(abs(x-f(x)));b$meanAbs<-summarize(abs(y-f(y)));levene_summary(a,b)}
method_name<-function(m)switch(m,z='獨立 Z：母體變異數已知',pooled="Student's t：等變異數",welch="Welch's t：不假設等變異數",paired='配對 t',one='單樣本 t')
hypothesis<-function(r,alternative=FALSE){op<-if(r$tail=='two')if(alternative)'≠' else '=' else if(r$tail=='left')if(alternative)'<' else '≥' else if(alternative)'>' else '≤';paste0(if(alternative)'H₁：' else 'H₀：',if(r$method=='one')'μ' else 'μ₁ − μ₂', ' ',op,' ',format(r$delta0,trim=TRUE,scientific=FALSE))}
critical_label<-function(r)switch(r$tail,two=paste0('±',fmt(r$critical)),left=fmt(-r$critical),right=fmt(r$critical))
result_frame<-function(results){
 frame<-do.call(rbind,lapply(results,function(r)data.frame(方法=method_name(r$method),估計值=fmt(r$difference),SE=fmt(r$se),檢定量=fmt(r$stat),df=if(is.finite(r$df))fmt(r$df,3) else '—',臨界值=critical_label(r),p值=pfmt(r$p),雙側CI下限=fmt(r$lower),雙側CI上限=fmt(r$upper),決策=if(r$reject)'拒絕 H₀' else '未能拒絕 H₀',check.names=FALSE)))
 distributions<-unique(vapply(results,function(r)r$distribution,character(1)))
 one_sample<-vapply(results,function(r)r$method=='one',logical(1))
 names(frame)[names(frame)=='估計值']<-if(all(one_sample))'平均數' else if(any(one_sample))'平均數／平均數差' else '平均數差'
 names(frame)[names(frame)=='檢定量']<-paste0('檢定量 ',paste0(distributions,'_obt',collapse='／'))
 names(frame)[names(frame)=='臨界值']<-paste0('臨界值 ',paste0(distributions,'_cv',collapse='／'))
 frame
}
svg_text<-function(x,y,label,color='#183d47',size=13,anchor='middle'){
 text<-gsub('([zt])_?(obt|cv)','\\1<tspan baseline-shift="sub" font-size="75%">\\2</tspan>',esc(label),perl=TRUE)
 sprintf('<text x="%.2f" y="%.2f" fill="%s" font-size="%s" text-anchor="%s" aria-label="%s">%s</text>',x,y,color,size,anchor,esc(label),text)
}
distribution_svg<-function(r){
 # Exact tail probabilities above; the grid is used only to draw areas.
 pdf<-if(r$distribution=='z')dnorm else function(x)dt(x,r$df)
 ci_cv<-if(r$distribution=='z')qnorm(.975) else qt(.975,r$df)
 ci_stats<-r$stat+c(-ci_cv,ci_cv)
 hi<-max(4.4,abs(ci_stats)+.65,r$critical+.6);xx<-sort(unique(c(seq(-hi,hi,length.out=1401),r$stat,-abs(r$stat),abs(r$stat),-r$critical,r$critical)));dens<-pdf(xx)
 X<-function(x)62+636*(x+hi)/(2*hi);Y<-function(y)245-145*y/max(dens)
 alpha_mask<-if(r$tail=='two')abs(xx)>=r$critical else if(r$tail=='left')xx<= -r$critical else xx>=r$critical
 p_mask<-if(r$tail=='two')abs(xx)>=abs(r$stat) else if(r$tail=='left')xx<=r$stat else xx>=r$stat
 arrow_id<-paste0('area-arrow-',gsub('[^A-Za-z0-9]','',paste(r$distribution,r$tail,fmt(r$stat,8),fmt(r$critical,8),r$df)))
 out<-c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 910 388" role="img" aria-label="α 拒絕域與 p-value 尾機率整合圖" style="width:100%%;font-family:Microsoft JhengHei,Arial,sans-serif"><defs><marker id="%s" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="8" markerHeight="8" orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 Z" fill="#1e40af" stroke="white" stroke-width="2" paint-order="stroke fill"/></marker><marker id="p-area-arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="8" markerHeight="8" orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 Z" fill="#c97908" stroke="white" stroke-width="2" paint-order="stroke fill"/></marker></defs><rect width="910" height="388" fill="white"/><g transform="translate(0,-25)">',arrow_id),svg_text(X(0),Y(pdf(0))-12,hypothesis(r)))
 shade<-function(mask,fill,opacity=1){
  run<-rle(mask);ends<-cumsum(run$lengths);starts<-ends-run$lengths+1;polygons<-character()
  for(i in which(run$values)){ids<-starts[i]:ends[i];polygons<-c(polygons,sprintf('<polygon points="%.2f,245 %s %.2f,245" fill="%s" fill-opacity="%s"/>',X(xx[ids[1]]),paste(sprintf('%.2f,%.2f',X(xx[ids]),Y(dens[ids])),collapse=' '),X(xx[ids[length(ids)]]),fill,opacity))}
  polygons
 }
 out<-c(out,shade(p_mask,'#fbbf24'),shade(alpha_mask,'#1e40af',.92))
 out<-c(out,sprintf('<polyline points="%s" fill="none" stroke="#344b58" stroke-width="2"/><path d="M62 245 H698" stroke="#344b58"/>',paste(sprintf('%.2f,%.2f',X(xx),Y(dens)),collapse=' ')))
 ticks<-seq(ceiling(-hi),floor(hi),by=1)
 for(tick in ticks)if(tick>=-hi&&tick<=hi)out<-c(out,sprintf('<path class="axis-tick" data-value="%s" d="M%.2f 245 V250" stroke="#536c76"/>',tick,X(tick)),svg_text(X(tick),268,format(tick,trim=TRUE),'#536c76',11))
 ci_bounds<-r$difference+c(-ci_cv,ci_cv)*r$se
 ci_ends<-X(ci_stats)
 ci_label<-paste0(if(r$method=='one')'平均數' else '平均數差異','的 95% CI（原始單位）：[',fmt(ci_bounds[1]),', ',fmt(ci_bounds[2]),']')
 cvs<-if(r$tail=='two')c(-r$critical,r$critical) else if(r$tail=='left')-r$critical else r$critical
 area_arrow<-function(x1,y1,x2,y2)sprintf('<path d="M%.2f %.2f L%.2f %.2f" fill="none" stroke="#1e40af" stroke-width="1.3" marker-end="url(#%s)"/>',x1,y1,x2,y2,arrow_id)
 p_area_arrow<-function(...){a<-gsub('#1e40af','#c97908',area_arrow(...),fixed=TRUE);a<-gsub(paste0('#',arrow_id),'#p-area-arrow',a,fixed=TRUE);halo<-sub('marker-end="[^"]+"','',a);halo<-gsub('#c97908','white',halo,fixed=TRUE);halo<-gsub('stroke-width="1.3"','stroke-width="4"',halo,fixed=TRUE);paste0(halo,a)}
 prob_text<-function(...)sub('<text ','<text stroke="white" stroke-width="2" paint-order="stroke" ',svg_text(...),fixed=TRUE)
 middle<-if(r$tail=='two')0 else if(r$tail=='left')r$critical/3 else -r$critical/3
 out<-c(out,svg_text(X(middle),157,paste0('1−α = ',fmt(1-r$alpha,3)),'#1e40af',14))
 area_label<-paste0(if(r$tail=='two')'α/2 = ' else 'α = ',fmt(if(r$tail=='two')r$alpha/2 else r$alpha,3))
 p_label<-paste0(if(r$tail=='two')'p/2 = ' else 'p = ',pfmt(if(r$tail=='two')r$p/2 else r$p))
 sides<-if(r$tail=='two')c(-1,1) else if(r$tail=='left')-1 else 1
 for(i in seq_along(sides)){
  side<-sides[i]
  p_boundary<-if(r$tail=='two')side*abs(r$stat) else r$stat
  targets<-c(cvs[i],p_boundary)+side*c(.18,.15)
  targets<-pmax(-hi+.02,pmin(hi-.02,targets))
  target_x<-X(targets)
  target_y<-245-.45*min(245-Y(pdf(targets)))
  label_limits<-if(r$tail!='two')c(86,674) else if(side<0)c(86,316) else c(444,674)
  label_center<-max(label_limits[1]+54,min(label_limits[2]-54,mean(target_x)+side*45))
  # Shared rows and matching horizontal order keep the two arrows from crossing.
  label_x<-label_center+108*(rank(target_x,ties.method='first')-1.5)
  out<-c(out,prob_text(label_x[1],188,area_label,'#1e40af',13),
   prob_text(label_x[2],188,p_label,'#c97908',13),
   area_arrow(label_x[1],197,target_x[1],target_y),
   p_area_arrow(label_x[2],197,target_x[2],target_y))
 }
 for(cv in cvs){
  cv_x<-X(cv)
  out<-c(out,area_arrow(cv_x,275,cv_x,245),svg_text(cv_x,290,paste0(if(cv<0)'−' else '+',if(r$distribution=='z')'zcv' else 'tcv',' = ',fmt(cv)),'#1e40af',12))
 }
 stat_line_top<-178
 out<-c(out,svg_text(X(r$stat)+if(r$stat<0)-8 else 8,stat_line_top-8,paste0(r$distribution,'_obt = ',fmt(r$stat)),'#dc2626',12,if(r$stat<0)'end' else 'start'))
 out<-c(out,sprintf('<path d="M%.2f %.2f V245" stroke="#dc2626" stroke-width="2.2"/>',X(r$stat),stat_line_top),svg_text(710,250,if(r$distribution=='z')'z' else paste0('t(',format(round(r$df,2),trim=TRUE),')'),'#183d47',12,'start'),
 sprintf('<path d="M62 324 H698" stroke="#cbd5e1"/><path d="M%.2f 316 V332" stroke="#536c76"/>',X(0)),
 sprintf('<path d="M%.2f 324 H%.2f M%.2f 317 V331 M%.2f 317 V331" fill="none" stroke="#c16a16" stroke-width="2.5"/>',ci_ends[1],ci_ends[2],ci_ends[1],ci_ends[2]),
 sprintf('<circle cx="%.2f" cy="324" r="4.5" fill="#dc2626" stroke="white" stroke-width="1.2"/>',X(r$stat)),
 svg_text(X(r$stat),311,paste0(if(r$method=='one')'平均數' else '平均數差',' = ',fmt(r$difference)),'#dc2626',12),
 svg_text(380,350,ci_label,'#dc2626',12),
 svg_text(380,372,'此雙側 CI 適用於雙尾比較，不適用於單尾比較情境。','#c32d3b',12),
 '</g></svg>');paste(out,collapse='')
}
mean_ci<-function(s,alpha=.05,method='t',sigma=NA){
 if(s$n<2)return(c(LL=NA_real_,UL=NA_real_))
 half<-if(method=='z')qnorm(1-alpha/2)*sigma/sqrt(s$n) else qt(1-alpha/2,s$n-1)*s$sd/sqrt(s$n)
 c(LL=s$mean-half,UL=s$mean+half)
}
mean_ci_svg<-function(a,b,labels=c('第一組','第二組'),alpha=.05,method='t',sigma1=NA,sigma2=NA){
 ss <- list(a,b)
 sigmas <- c(sigma1,sigma2)
 ci <- vapply(1:2,function(i)mean_ci(ss[[i]],alpha,method,sigmas[i]),numeric(2))
 lo <- ci['LL',]
 hi <- ci['UL',]
 rg <- range(lo,hi)
 X <- function(x) 150 + 130*(x-mean(rg))/max(diff(rg),.Machine$double.eps)
 title <- paste0(fmt((1-alpha)*100,1),'% 各組平均數 ',method,' CI')
 out <- paste0('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 300 88" role="img" aria-label="',
  esc(paste(title,paste(labels,collapse='、'))),'">')
 for(i in 1:2){
  y <- 20+(i-1)*44
  col <- c('#347f90','#7738b5')[i]
  lower <- X(lo[i])
  upper <- X(hi[i])
  center <- X(ss[[i]]$mean)
  out <- c(out,
   sprintf('<path d="M%.2f %d H%.2f M%.2f %d v6 M%.2f %d v6" stroke="%s" stroke-width="2"/><circle cx="%.2f" cy="%d" r="3" fill="%s"/>',
    lower,y,upper,lower,y-3,upper,y-3,col,center,y,col),
   svg_text(lower,y-7,paste0('LL=',fmt(lo[i])),col,10,'end'),
   svg_text(upper,y-7,paste0('UL=',fmt(hi[i])),col,10,'start'),
   svg_text(center,y+15,paste0('mean=',fmt(ss[[i]]$mean)),col,10))
 }
 paste(c(out,'</svg>'),collapse='')
}
