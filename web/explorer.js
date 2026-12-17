"use strict";
const data=JSON.parse(document.getElementById("briefData").textContent);
const reports=data.ai?.reports??{};
const stocks=(data.stocks??[]).filter(stock=>stock.available&&Array.isArray(stock.prices)&&stock.prices.length);
const $=id=>document.getElementById(id);
const escapeHtml=value=>String(value??"—").replace(/[&<>"']/g,c=>({"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;","'":"&#39;"})[c]);
const format=(value,digits=0)=>Number.isFinite(value)?value.toLocaleString("ko-KR",{minimumFractionDigits:digits,maximumFractionDigits:digits}):"—";
const money=value=>Number.isFinite(value)?format(value)+"원":"—";
const pct=(value,unit="%")=>Number.isFinite(value)?(value>0?"+":"")+format(value,2)+unit:"—";
const point=value=>Number.isFinite(value)?format(value,2)+"p":"—";
const item=(label,value)=>"<div><dt>"+escapeHtml(label)+"</dt><dd>"+escapeHtml(value)+"</dd></div>";
let selected=stocks[0],period=60,rows=[],plot=[],focus=-1;
const nav=[...document.querySelectorAll(".nav a")];
function markSection(){
  const active=nav.find(link=>!link.hidden&&link.hash===location.hash)||nav[0];
  nav.forEach(link=>link===active?link.setAttribute("aria-current","location"):link.removeAttribute("aria-current"));
}
window.addEventListener("hashchange",markSection);
$("stockSelect").innerHTML=stocks.map(s=>'<option value="'+escapeHtml(s.code)+'">'+escapeHtml(s.name+" "+s.code)+'</option>').join("");
$("watchRows").innerHTML=stocks.map(s=>"<tr><th><button type='button' class='table-stock' data-stock='"+escapeHtml(s.code)+"'>"+escapeHtml(s.name)+"</button></th>"+[money(s.latest.close),pct(s.latest.daily),pct(s.latest.momentum),pct(s.latest.relative,"%p")].map(v=>"<td>"+escapeHtml(v)+"</td>").join("")+"</tr>").join("");
$("watchToggle").hidden=stocks.length<2;
$("watchToggle").textContent=stocks.length+"종목 비교";
$("watchToggle").addEventListener("click",()=>{
  const panel=$("watchOverview");
  panel.hidden=!panel.hidden;
  $("watchToggle").setAttribute("aria-expanded",String(!panel.hidden));
});
$("watchRows").addEventListener("click",event=>{
  const button=event.target.closest("[data-stock]");
  if(button) changeStock(button.dataset.stock);
});
$("stockSelect").addEventListener("change",event=>changeStock(event.target.value));
$("periodButtons").addEventListener("click",event=>{
  const button=event.target.closest("[data-days]");
  if(!button)return;
  period=Number(button.dataset.days);
  $("periodButtons").querySelectorAll("button").forEach(b=>b.setAttribute("aria-pressed",String(b===button)));
  drawChart();
});
["useMA20","useMA60"].forEach(id=>$(id).addEventListener("change",()=>drawChart(focus)));
$("chartDate").addEventListener("input",event=>setFocus(Number(event.target.value)));
$("marketSvg").addEventListener("pointermove",event=>{
  if(event.pointerType==="touch")return;
  moveToPoint(event);
});
$("marketSvg").addEventListener("click",moveToPoint);
function moveToPoint(event){
  const svg=$("marketSvg");
  const screen=svg.getScreenCTM();
  if(!screen||!rows.length)return;
  const p=svg.createSVGPoint();p.x=event.clientX;p.y=event.clientY;
  const x=p.matrixTransform(screen.inverse()).x;
  setFocus(Math.round((x-78)/834*rows.length-.5));
}
function changeStock(code){
  const match=stocks.find(s=>s.code===code);
  if(!match)return;
  selected=match;
  $("stockSelect").value=code;
  const l=match.latest;
  $("stockName").textContent=match.name;
  $("stockMeta").textContent=code+" · "+match.sector;
  $("heroPrice").textContent=money(l.close);
  [["heroDaily",l.daily],["heroMomentum",l.momentum]].forEach(([id,value])=>{
    $(id).textContent=pct(value);
    $(id).parentElement.className=value<0?"negative":"positive";
  });
  $("stockDate").textContent="시세 기준 "+l.date+" 종가 · "+(data.data_mode==="snapshot"?"저장 자료로 재현":match.mode==="live"?"온라인 수집":"저장 시세(온라인 실패)");
  $("runNote").textContent=(match.issues??[]).length?"참고: "+match.issues.join(" / "):"";
  $("companyStats").innerHTML=[
    item("코스피 최신 종가"+(l.market_date?" ("+l.market_date.slice(5)+")":""),point([...match.prices].reverse().find(p=>Number.isFinite(p.adj_m))?.adj_m)),
    item("20일 코스피 대비",pct(l.relative,"%p")),
    item("20일 업종 ETF 대비",pct(l.industry,"%p")),
    item("20일 연율화 변동성",pct(l.volatility).replace(/^\+/,"")),
    item("60일 최대낙폭",pct(l.mdd)),
    item("전 20일 평균 대비 거래량",format(l.volume_ratio,2)+"배")
  ].join("");
  const ai=reports[code]??{};
  const deep=ai.deep??null;
  if(deep)showBriefing(match,deep);else showLead(match,ai,false);
  showDeep(match,deep);
  showSecondary(match);
  showStatements(match);
  showResearch(match,ai);
  showSummary(ai,match);
  drawChart();
  markSection();
}
function showSecondary(stock){
  const f=stock.finance??{};
  const tableRows=(stock.backtest??[]).map(r=>"<tr><th>"+escapeHtml(r.view)+"</th><td>"+format(r.n)+"</td><td>"+pct(r.mean_excess,"%p")+"</td><td>"+(Number.isFinite(r.hit_pct)?format(r.hit_pct,1)+"%":"—")+"</td></tr>").join("");
  $("secondaryEvidence").innerHTML="<article class='card'><h3>연간 확정 재무 지표</h3><dl class='keydata'>"+
    [item("결산 연월",f.period),item("매출 성장률",pct(f.growth)),item("영업이익률",pct(f.margin).replace(/^\+/,"")),item("ROE",pct(f.roe).replace(/^\+/,"")),item("PER",format(f.per,2)+"배"),item("PBR",format(f.pbr,2)+"배")].join("")+"</dl></article>"+
    "<article class='card'><h3>5거래일 백테스트</h3><table><thead><tr><th>신호</th><th>표본 수</th><th>시장 대비 평균</th><th>방향 일치율</th></tr></thead><tbody>"+tableRows+"</tbody></table><p class='small'>A 신호 = 종가가 20일 평균 위인지, MACD가 0보다 큰지, 20거래일 수익률이 양수인지 세 가지를 본다. 2개 이상이 맞으면 강세, 1개 이하면 약세. 신호 다음 거래일 시가에 사서 5거래일 뒤 코스피 대비 초과수익을 잰다(5거래일 간격 비중복 표본, 거래 비용 차감 전). 방향 일치율이 50% 근처면 예측력이 있다고 보기 어렵다.</p></article>";
}
function showStatements(stock){
  const st=stock.statements;
  if(!st){$("statementTables").innerHTML="";$("statementNote").textContent="";return;}
  const bn=v=>Number.isFinite(v)?format(v/1e6,1)+"조":"—";
  const chg=(a,b)=>Number.isFinite(a)&&Number.isFinite(b)?((b-a)>0?"+":"")+format((b-a)/1e6,1)+"조":"—";
  const order=["quarter","balance","cash","annual"];
  const tables=order.filter(k=>st.periods?.[k]).map(k=>{
    const p=st.periods[k],rows=st.rows.filter(r=>r.statement===k);
    return "<article class='card tablewrap'><h3>"+escapeHtml(p.name)+"</h3><table><thead><tr><th>계정</th><th>"+escapeHtml(p.previous)+"</th><th>"+escapeHtml(p.current)+"</th><th>증감</th></tr></thead><tbody>"+
      rows.map(r=>"<tr><th scope='row'>"+escapeHtml(r.account)+"</th><td>"+bn(r.previous)+"</td><td>"+bn(r.current)+"</td><td>"+chg(r.previous,r.current)+"</td></tr>").join("")+"</tbody></table></article>";
  });
  const d=(st.derived??[]).map(r=>{
    const f=v=>!Number.isFinite(v)?"—":r.unit==="%"?format(v,1)+"%":bn(v);
    const p=st.periods?.[r.basis];
    return "<tr><th scope='row'>"+escapeHtml(r.metric)+"</th><td>"+f(r.previous)+"</td><td>"+f(r.current)+"</td><td class='small'>"+escapeHtml(p?p.previous+" → "+p.current:"")+"</td></tr>";
  }).join("");
  $("statementNote").textContent=(st.basis||"연결")+" 재무제표 · 조 원 · 기간이 표마다 다름";
  $("statementTables").innerHTML="<div class='twocol'>"+tables.join("")+"</div>"+
    "<article class='card tablewrap ready'><h3>재무제표로 계산한 지표</h3><table><thead><tr><th>지표</th><th>이전</th><th>최근</th><th>비교 기간</th></tr></thead><tbody>"+d+"</tbody></table>"+
    "<p class='small'>R 검증: "+escapeHtml((st.checks??[]).join(" · "))+" — 모두 통과한 경우에만 표시. "+
    (st.source?.url?'출처 <a href="'+safeLink(st.source.url)+'" target="_blank" rel="noopener noreferrer">'+escapeHtml(st.source.label)+'</a>':"")+"</p></article>";
}
const researchGroups=[
  ["press","국내 기사","news"],["foreign","해외 기사","foreign"],["official","회사 발표·경영","management"],
  ["analyst","증권사 리포트","analyst"],["community","네이버 토론실","community"],["dc","디시 한국 주식","community"]
];
function safeLink(url){
  return /^https?:\/\//i.test(url??"")?escapeHtml(url):"";
}
function evidenceList(items){
  return items.map(row=>{
    const href=safeLink(row.url),label=escapeHtml(row.title);
    return '<li id="evidence-'+escapeHtml(row.id)+'"><b>'+escapeHtml(row.id)+'</b> '+
      (href?'<a href="'+href+'" target="_blank" rel="noopener noreferrer">'+label+"</a>":label)+
      (safeLink(row.original_url)&&row.original_url!==row.url?' · <a href="'+safeLink(row.original_url)+'" target="_blank" rel="noopener noreferrer">PDF 원문</a>':"")+
      "<small>"+escapeHtml([row.source,row.published,(row.key_sentences??[]).length?"본문 확인"+(row.pages?" · "+row.text_pages+"/"+row.pages+"쪽 텍스트":row.body_chars?" · "+format(row.body_chars)+"자":""):(row.body_kind&&row.body_kind!=="본문 확보 실패"?row.body_kind:"제목만 확인"),row.body_error].filter(Boolean).join(" · "))+"</small></li>";
  }).join("");
}
function citedSummary(text,items,requireIds=[]){
  if(typeof text!=="string")return "";
  const ids=new Set(items.map(item=>item.id));
  const citations=[...text.matchAll(/\[([NFORDC][0-9]+)\]/g)].map(m=>m[1]);
  if(!citations.length||citations.some(id=>!ids.has(id))||(requireIds.length&&!citations.some(id=>requireIds.includes(id))))return "";
  return escapeHtml(text).replace(/\[([NFORDC][0-9]+)\]/g,(_,id)=>'<a href="#evidence-'+id+'" class="src">['+id+']</a>');
}
function showLead(stock,ai,editorial){
  const q=stock.latest;
  const directional=q.daily>0?"당일 상승":q.daily<0?"당일 하락":"당일 보합";
  const relative=q.relative<0?"20거래일 코스피 대비 약세":q.relative>0?"20거래일 코스피 대비 강세":"시장 대비 성과 확인";
  const title=editorial?"메모리 수요는 강하다는 전망. 이익 추정치는 왜 내려갔나?":directional+" · "+relative;
  const editorialText="KB증권은 메모리 수요가 둔화된다는 신호가 없다고 봤지만, 미래에셋증권은 환율과 평균판매가격 가정을 조정해 2027년 영업이익 추정치를 8.4% 낮췄어.";
  const fallback="종가 "+money(q.close)+", 전일 대비 "+pct(q.daily)+", 20거래일 코스피 대비 "+pct(q.relative,"%p")+".";
  const f=stock.finance??{};
  const sections=[
    ["시장",money(q.close)+" · 당일 "+pct(q.daily)+" · 20거래일 "+pct(q.momentum)],
    ["실적",f.period?"연간 결산 "+f.period+" · 영업이익률 "+(Number.isFinite(f.margin)?format(f.margin,2)+"%":"—"):"해당 종목의 저장 재무 자료 없음"],
    ["확인 항목",editorial?"메모리 판매단가·출하량과 반도체 이익률":"시장 대비 성과, 직전 고가·저가, 실적과 수급의 후속 변화"]
  ];
  const links=editorial?'<a href="#edition-analysts">증권사 전망 비교</a><a href="#edition-watch">IR 확인 일정</a>':'<a href="#issues">이슈별 검증</a><a href="#watch">다음 확인 항목</a>';
  $("stockSummary").innerHTML="<h2>"+escapeHtml(title)+"</h2><p>"+escapeHtml(editorial?editorialText:(ai.summary||fallback))+"</p>"+
    "<ul class='lead-facts'>"+sections.map(([label,value])=>"<li><strong>"+label+"</strong><span>"+escapeHtml(value)+"</span></li>").join("")+"</ul>"+
    "<div class='edition-menu'>"+links+"</div>";
}
// AI 문장의 근거 번호를 해당 자료로 잇는다: 원문(N·F·O·R·C·D) → 출처 목록, P1 → 시세, S·B → 재무·백테스트, M → 거시 지표.
function refTarget(id){
  if(/^[NFORDC]\d+$/.test(id))return "#evidence-"+id;
  if(/^P\d+$/.test(id))return "#market-chart";
  if(/^[SB]\d+$/.test(id))return "#stats";
  if(/^M\d+$/.test(id))return "#macro-ref-"+(Number(id.slice(1))-1);
  return "";
}
function cite(text){
  if(typeof text!=="string"||!text.length)return "—";
  return escapeHtml(text).replace(/\[([A-Z]{1,2}\d+)\]/g,(m,id)=>{const t=refTarget(id);return t?'<a href="'+t+'" class="src">['+id+']</a>':"";});
}
const basisTag=b=>'<span class="tag '+(b==="사실"?"verified":b==="추론"?"forecast":"unclear")+'">'+escapeHtml(b||"혼합")+'</span>';
function briefingDate(){
  const t=(data.research_collected_at||data.generated_at||"").slice(0,10);
  const d=new Date(t+"T00:00:00");
  return Number.isNaN(d.getTime())?t:(d.getMonth()+1)+"월 "+d.getDate()+"일";
}
function showBriefing(stock,deep){
  const q=stock.latest,b=deep.briefing??{};
  const metrics=[["전일 종가",money(q.close)],["전일 등락률",pct(q.daily)],["최근 20거래일",pct(q.momentum)],
    ["코스피 대비",pct(q.relative,"%p")],["20일 이동평균선",money([...stock.prices].reverse().find(p=>Number.isFinite(p.ma20_raw))?.ma20_raw)],
    ["RSI(14)",Number.isFinite(q.rsi)?format(q.rsi,1):"—"]];
  const list=(rows)=>"<ul class='brief-list'>"+(rows??[]).map(r=>"<li>"+basisTag(r.basis)+" "+cite(r.text)+"</li>").join("")+"</ul>";
  $("stockSummary").innerHTML="<p class='meta'>"+escapeHtml(stock.name+" | "+briefingDate()+" 모닝 브리핑")+"</p>"+
    "<h2>"+escapeHtml(String(b.headline??"").replace(/\s*\[[A-Z]{1,2}\d+\]/g,""))+"</h2>"+
    "<table class='brief-metrics'><tbody>"+metrics.map(([k,v])=>"<tr><th scope='row'>"+k+"</th><td>"+escapeHtml(v)+"</td></tr>").join("")+"</tbody></table>"+
    "<div class='brief-cols'><div><h3>긍정적 근거</h3>"+list(b.positives)+"</div><div><h3>부정적 근거</h3>"+list(b.negatives)+"</div></div>"+
    "<h3>판단을 바꿀 핵심 변수</h3><ul class='brief-list'>"+(b.variables??[]).map(v=>"<li><b>"+escapeHtml(v.variable)+"</b> — "+cite(v.why)+"</li>").join("")+"</ul>"+
    "<h3>종합 해석</h3><p>"+cite(b.summary)+"</p>"+
    (b.changes?"<h3>어제와 달라진 점</h3><p>"+cite(b.changes)+"</p>":"")+
    "<div class='edition-menu'><a href='#deep'>AI 심층 분석</a><a href='#judgment'>AI 종합 판단</a><a href='#issues'>교차 검증</a></div>"+
    "<p class='small ai-prov'>"+escapeHtml(aiProvenance())+"</p>";
}
function aiProvenance(){
  const ai=data.ai??{};
  return (ai.provider==="Gemini"?"Gemini가 R의 수집·계산 자료를 읽고 작성":"R 규칙 기반 해설")+" · "+(ai.status||"")+(ai.analyzed_at?" · 분석 "+ai.analyzed_at+" KST":"");
}
function aiNote(title,text){
  return text?"<article class='card ready ai-note'><h3><span class='tag forecast'>AI 해설</span> "+escapeHtml(title)+"</h3><p>"+cite(text)+"</p></article>":"";
}
function showDeep(stock,deep){
  const ai=data.ai??{};
  if(!deep){
    const reason=ai.status||"AI 분석 없음";
    const msg="<article class='card'><h3>이번 리포트에는 Gemini 분석이 없습니다</h3><p class='small'>"+escapeHtml(reason)+
      "</p><p class='small'>GitHub 저장소 Settings → Secrets → Actions에 GEMINI_API_KEY를 넣으면 다음 아침 실행부터 AI 심층 분석·종합 판단이 생성되고, 저장된 분석은 키 없이도 그대로 재현됩니다.</p></article>";
    $("deepQa").innerHTML=msg;$("judgmentBox").innerHTML="";
    $("deepStatus").textContent="AI 분석 없음";
    ["aiPrice","aiMacro","aiFinancials","analystCompare"].forEach(id=>$(id).innerHTML="");
    return;
  }
  $("deepStatus").textContent="Gemini · 질문별 근거 번호를 누르면 원자료로 이동";
  $("deepQa").innerHTML="<div class='qa-list'>"+(deep.deep_qa??[]).map(x=>"<article class='card'><h3>"+escapeHtml(x.question)+"</h3><p>"+basisTag(x.basis)+" "+cite(x.answer)+"</p></article>").join("")+"</div>";
  const j=deep.judgment??{};
  const rows=[["단기 전망 (1주)",j.short_term],["중기 전망 (1~3개월)",j.mid_term],["장기 전망",j.long_term],["매수 근거",j.buy_case],["매도(비중 축소) 근거",j.sell_case],["관망 근거",j.hold_case],["판단의 불확실성",j.uncertainty]];
  const au=ai.audit??{};
  const unverified=[].concat(au.unverified_numbers??[]);
  $("judgmentBox").innerHTML="<article class='card tablewrap'><table><tbody>"+rows.map(([k,v])=>"<tr><th scope='row'>"+k+"</th><td>"+cite(v)+"</td></tr>").join("")+"</tbody></table></article>"+
    "<div class='three ready'>"+(deep.scenarios??[]).map(sc=>"<article class='card scenario scenario-"+escapeHtml(sc.name)+"'><h3>"+escapeHtml(sc.name)+" 시나리오</h3><p><b>현실화 조건</b> "+cite(sc.conditions)+"</p><p><b>먼저 나타날 신호</b> "+cite(sc.signals)+"</p></article>").join("")+"</div>"+
    "<p class='small ready'>AI 의견은 수집 자료에 근거한 해석이며 투자 권유가 아닙니다. 확률과 자체 목표주가는 생성하지 않도록 했고, R이 응답을 검사해 "+
    "근거 번호 "+format(au.citations??0)+"개를 확인"+((au.removed_sentences??[]).length?", 규칙을 어긴 문장 "+au.removed_sentences.length+"개를 제거":"")+"했습니다."+
    (unverified.length?" 원자료에서 그대로 확인되지 않는 수치(AI가 계산했거나 옮긴 값): "+escapeHtml(unverified.join(", "))+".":"")+"</p>";
  const s=deep.sections??{};
  $("aiPrice").innerHTML=aiNote("주가 움직임",s.price);
  $("aiMacro").innerHTML=aiNote("거시경제가 이 기업에 미치는 영향",s.macro);
  $("aiFinancials").innerHTML=aiNote("재무제표 해석",s.financials);
  const cmp=deep.analyst_compare??[];
  $("analystCompare").innerHTML=cmp.length?"<article class='card ready tablewrap'><h3><span class='tag forecast'>AI 비교</span> 보수적 전망 vs 낙관적 전망</h3><table><thead><tr><th>비교 기준</th><th>상대적으로 보수적인 전망</th><th>상대적으로 낙관적인 전망</th></tr></thead><tbody>"+
    cmp.map(c=>"<tr><th scope='row'>"+escapeHtml(c.dimension)+"</th><td>"+cite(c.conservative)+"</td><td>"+cite(c.optimistic)+"</td></tr>").join("")+"</tbody></table></article>":"";
}
function referenceLink(id){
  return /^[NFORDC]\d+$/.test(id??"")?'<a href="#evidence-'+id+'" class="src">['+id+']</a>':"";
}
function sourceCard(group,title,summary,limit=3){
  const rows=group?.items??[];
  const highlights=rows.slice(0,limit).map(row=>{
    const meta=[row.source,row.published].filter(Boolean).join(" · ");
    return '<li><strong>'+escapeHtml(row.title)+'</strong> '+referenceLink(row.id)+
      (meta?'<span class="article-meta">'+escapeHtml(meta)+'</span>':"")+
      (row.key_sentences?.length?'<p class="source-excerpt">'+escapeHtml([].concat(row.key_sentences)[0])+'</p>':row.excerpt?'<p class="source-excerpt">'+escapeHtml(row.excerpt)+'</p>':"")+
      (row.cluster_size>1?'<span class="article-meta">같은 이슈 기사 '+row.cluster_size+'건</span>':"")+'</li>';
  }).join("");
  const noData=group?.status??"자료가 수집되지 않았습니다.";
  const read=rows.filter(row=>(row.key_sentences??[]).length).length;
  const state=rows.length?(read?"본문 확인 "+read+"/"+rows.length+"건":"제목만 "+rows.length+"건"):"0건";
  return "<article class='card evidence-panel'><header><h3>"+escapeHtml(title)+"</h3><span class='source-state'>"+state+"</span></header>"+
    (summary?"<p class='note'>"+summary+"</p>":"")+
    (highlights?'<ul class="source-highlights">'+highlights+'</ul>':'<p class="small empty-source">'+escapeHtml(noData)+'</p>')+"</article>";
}
function analystPanel(group,summary,analyses=[]){
  const rows=(group?.items??[]).filter(row=>row.body_ok===true);
  const notes=new Map(Array.isArray(analyses)?analyses.map(row=>[row.id,row]):[]);
  const shown=rows.filter(row=>notes.has(row.id));
  const unread=(group?.items??[]).filter(row=>!notes.has(row.id));
  if(!shown.length)return "<div class='card'><h3>증권사 리포트 본문 분석</h3><p class='small'>"+
    escapeHtml((group?.items??[]).length+"건의 목록 중 원문 분석 결과가 없습니다. 자료별 조회 상태는 맨 아래 출처에 표시합니다.")+"</p></div>";
  const body=shown.map(row=>{
    const entry=notes.get(row.id);
    const coverage=row.pages?"PDF "+row.text_pages+"/"+row.pages+"쪽 텍스트 확인":(row.body_kind||"본문");
    return '<tr><th scope="row">'+escapeHtml(row.source)+'<span class="article-meta">'+escapeHtml(row.published||"")+'</span></th>'+
      '<td>'+(entry.stance?'<span class="tag '+(entry.stance==="상대적 보수"?"unclear":entry.stance==="상대적 낙관"?"verified":"forecast")+'">'+escapeHtml(entry.stance)+'</span> ':'')+cite(entry.summary)+' '+referenceLink(row.id)+'<span class="article-meta">'+escapeHtml(row.title+" · "+coverage)+'</span></td>'+
      '<td>'+(entry.assumption?'<b>가정</b> '+cite(entry.assumption)+'<br><b>위험</b> ':'')+cite(entry.risk)+'</td></tr>';
  }).join("");
  return "<div class='card tablewrap'><h3>증권사별 핵심과 리스크</h3><table><thead><tr><th>증권사</th><th>본문 핵심</th><th>가정·위험</th></tr></thead><tbody>"+body+"</tbody></table>"+
    (summary?"<p class='note'>"+summary+"</p>":"")+
    (unread.length?"<p class='small'>본문을 확보하지 못한 리포트 "+unread.length+"건: "+unread.map(row=>escapeHtml(row.source+" ‘"+row.title+"’")+" "+referenceLink(row.id)).join(", ")+" · 제목만 확인</p>":"")+"</div>";
}
function showResearch(stock,ai){
  const deep=ai.deep;
  const groups={...stock.research};
  if(!groups.press&&(stock.news??[]).length){
    groups.press={status:"저장 시점에 수집한 최신 기사",items:stock.news.map((row,i)=>({...row,id:"N"+(i+1),detail:"제목"}))};
  }
  const all=researchGroups.flatMap(([key])=>groups[key]?.items??[]);
  const findSummary=key=>{
    const config=researchGroups.find(group=>group[0]===key);
    const wanted=(groups[key]?.items??[]).map(row=>row.id);
    return wanted.length?citedSummary(ai[config[2]],all,wanted):"";
  };
  const publicationMix=new Set((groups.press?.items??[]).map(x=>x.source).filter(Boolean));
  const foreignCount=groups.foreign?.items?.length??0;
  const crossNews=findSummary("foreign");
  const foreignLead=groups.foreign?.items?.[0];
  const domesticLead=groups.press?.items?.[0];
  $("pressResearch").innerHTML=sourceCard(groups.press,"국내 기사",findSummary("press"))+
    "<article class='card'><h3>국내·해외 기사 비교</h3><dl class='keydata'>"+
    item("국내 매체",format(publicationMix.size)+"곳")+item("해외 기사",format(foreignCount)+"건")+
    "</dl>"+(crossNews?"<p class='note'>"+crossNews+"</p>":
    '<dl class="source-compare">'+[["국내 대표 제목",domesticLead],["해외 대표 제목",foreignLead]].map(([label,row])=>
      "<div><dt>"+label+"</dt><dd>"+(row?escapeHtml(row.title)+" "+referenceLink(row.id):"확보한 기사 없음")+"</dd></div>"
    ).join("")+"</dl>")+"</article>";
  $("internationalResearch").innerHTML=sourceCard(groups.foreign,"해외 산업·기사",findSummary("foreign"))+
    sourceCard(groups.official,"회사 발표·경영",findSummary("official"));
  const analystIds=(groups.analyst?.items??[]).filter(row=>row.body_ok===true).map(row=>row.id);
  const analystSummary=analystIds.length?citedSummary(ai.analyst,analystIds.map(id=>({id})),analystIds):"";
  $("analystResearch").innerHTML=analystPanel(groups.analyst,analystSummary,deep?.analyst_items??ai.analyst_items);
  const counts=["community","dc"].map(key=>(groups[key]?.items??[]).filter(row=>row.body_ok===true).length);
  const communityBodies=["community","dc"].flatMap(key=>(groups[key]?.items??[]).filter(row=>row.body_ok===true));
  const community=citedSummary(ai.community,communityBodies);
  $("communityResearch").innerHTML="<article class='card'><h3>네이버 종목토론실</h3><p>본문 "+counts[0]+"건 / 목록 "+(groups.community?.items?.length??0)+"건</p></article>"+
    "<article class='card'><h3>디시 한국 주식</h3><p>본문 "+counts[1]+"건 / 목록 "+(groups.dc?.items?.length??0)+"건</p></article>";
  const topics=(ai.community_topics??[]).map(topic=>{
    const prevailing=citedSummary(topic.prevailing,communityBodies);
    if(!prevailing)return "";
    const counter=citedSummary(topic.counter,communityBodies);
    const verify=deep?.community_topics?.find(t=>t.title===topic.title)?.verifiable;
    return "<tr><th scope='row'>"+escapeHtml(topic.title)+"</th><td>"+prevailing+"</td><td>"+
      (counter||cite(topic.counter))+"</td>"+(deep?"<td>"+cite(verify??"—")+"</td>":"")+"</tr>";
  }).join("");
  $("communityCompare").innerHTML="<article class='card ready tablewrap'><h3>커뮤니티 의견 종합</h3>"+
    (community?"<p class='note'>"+community+"</p>":"<p class='small'>분석에 사용할 게시글 본문이 확보되지 않았습니다.</p>")+
    (deep?.community_quality?"<p class='small'><b>표본과 신뢰도</b> · "+cite(deep.community_quality)+"</p>":"")+
    (topics?"<table><thead><tr><th>논점</th><th>반복된 주장과 이유</th><th>반론·해석 차이</th>"+(deep?"<th>사실 확인</th>":"")+"</tr></thead><tbody>"+topics+"</tbody></table>":"")+"</article>";
  const combined=citedSummary(ai.watch,all);
  $("crossAnalysis").innerHTML=combined?"<article class='card ready'><h3>출처가 갈리는 지점</h3><p class='note'>"+combined+"</p></article>":"";
  renderSources(groups);
  $("researchTiming").textContent=data.research_collected_at?"수집 기준 "+data.research_collected_at+" KST":"저장 자료 기준";
  const q=stock.latest;
  const facts=[
    ["주가와 시장","종가 "+money(q.close)+" · 전일 "+pct(q.daily)+" · 20거래일 코스피 대비 "+pct(q.relative,"%p"),"시장 반등과 종목 강세를 구분하려면 여러 거래일의 상대 수익률을 비교."],
    ["거래량과 변동성","전 20거래일 평균 대비 "+format(q.volume_ratio,2)+"배 · 20일 연율화 변동성 "+format(q.volatility,2)+"%","가격 움직임이 거래량 증가와 동반되는지 확인."],
    ["기업과 컨센서스","공개 리포트 "+(groups.analyst?.items?.length??0)+"건 · 회사 관련 자료 "+(groups.official?.items?.length??0)+"건","증권사 가정과 실제 공시의 매출·이익·사업 전망을 대조."]
  ];
  if(deep?.cross_checks?.length){
    $("issueRows").innerHTML=deep.cross_checks.map(c=>"<tr><th scope='row'>"+escapeHtml(c.topic)+"</th><td>"+cite(c.observed)+"</td><td>"+cite(c.interpretation)+"</td></tr>").join("");
  }else $("issueRows").innerHTML=facts.map(([topic,observed,reason])=>"<tr><th scope='row'>"+escapeHtml(topic)+"</th><td>"+escapeHtml(observed)+"</td><td>"+escapeHtml(reason)+"</td></tr>").join("");
  if(deep?.briefing?.variables?.length){
    $("watchItems").innerHTML="<h3>판단을 바꿀 핵심 변수</h3><ol class='watch-list ready'>"+deep.briefing.variables.map(v=>"<li><b>"+escapeHtml(v.variable)+"</b> — "+cite(v.why)+"</li>").join("")+"</ol>";
  }else $("watchItems").innerHTML="<h3>다음 브리핑에서 확인할 항목</h3><ol class='watch-list ready'><li>최근 20거래일 고가·저가와 시장 대비 흐름이 바뀌었는지.</li><li>거래량 변화가 다음 거래일에도 이어지는지.</li><li>새 실적 발표나 리포트에서 가정과 전망이 수정됐는지.</li></ol>"+
    (combined?"<p class='note'>"+combined+"</p>":"");
}
function renderSources(groups){
  const buckets=researchGroups.map(([key,title])=>{
    const group=groups[key],rows=group?.items??[];
    const links=rows.length?'<ul class="evidence-list">'+evidenceList(rows)+'</ul>':"";
    const detail=group?.detail?"<br>"+escapeHtml(group.detail):"";
    return '<details><summary>'+title+' · '+rows.length+'건</summary><p class="small">'+
      escapeHtml(group?.status||"이 실행에서 확보한 자료 없음")+detail+'</p>'+links+'</details>';
  }).join("");
  const macro=(data.macro??[]).map((row,i)=>'<li id="macro-ref-'+i+'"><a href="'+safeLink(row.url)+
    '" target="_blank" rel="noopener noreferrer">'+escapeHtml(row.label+' · '+(row.source||'FRED'))+'</a></li>').join("");
  $("activeSources").innerHTML='<div class="detail-list">'+buckets+
    (macro?'<details><summary>거시 지표 출처</summary><ul class="evidence-list">'+macro+'</ul></details>':"")+'</div>';
}
function showFooter(){
  const macroSources=[...new Set((data.macro??[]).map(m=>String(m.source||"").replace(/\s+\S+$/,"")).filter(Boolean))];
  if(macroSources.length)$("footerNote").textContent=$("footerNote").textContent.replace(/커뮤니티 · ([^.]+)\./,"커뮤니티 · $1 / 거시 · "+macroSources.join("·")+".");
}
function showMacro(){
  $("macroItems").innerHTML=(data.macro??[]).map((row,i)=>"<article class='card'><h3>"+escapeHtml(row.label)+"</h3><p class='market-value'>"+
    (Number.isFinite(row.value)?escapeHtml(format(row.value,2)+row.unit):"자료 없음")+
    "</p><p class='small'>"+escapeHtml([row.date?row.date+" 관측":row.status||"관측일 미확인",row.source].filter(Boolean).join(" · "))+" · <a class='src' href='#macro-ref-"+i+"'>[M"+(i+1)+"]</a></p></article>").join("")||
    "<p class='small'>현재 파일에 거시 지표 관측값이 없습니다.</p>";
}
function showSummary(ai,stock){
  const fields=[["종목 브리핑","summary"],["재무·가격 지표","valuation"],["뉴스 요약","news"]];
  const sections=fields.filter(([,key])=>typeof ai[key]==="string"&&ai[key].length);
  const status=$("summaryStatus");
  if(sections.length){
    status.textContent=(data.ai?.provider||"AI")+" 요약";
    $("cachedAi").innerHTML=sections.map(([label,key])=>"<article><h3>"+label+"</h3><p>"+escapeHtml(ai[key])+"</p></article>").join("");
    return;
  }
  const sourceReason=/API 키 미설정/.test(data.ai?.status??"")?
    "Gemini API 키를 찾지 못해 AI 요약이 생성되지 않았습니다. 아래는 수집된 자료를 바탕으로 표시한 요약입니다.":
    "이번 실행의 Gemini 요약이 없습니다. 아래는 수집된 자료를 바탕으로 표시한 요약입니다.";
  status.textContent="수집 자료 요약";
  const q=stock.latest, sums=researchGroups.map(([key,label])=>item(label,(stock.research?.[key]?.items?.length??0)+"건"));
  $("cachedAi").innerHTML="<article><h3>AI 요약 생성 상태</h3><p class='small'>"+escapeHtml(sourceReason)+"</p><dl class='keydata'>"+sums.join("")+
    "</dl></article><article><h3>관측된 시장 지표</h3><dl class='keydata'>"+
    [item("종가",money(q.close)),item("전일 대비",pct(q.daily)),item("20거래일 코스피 대비",pct(q.relative,"%p")),
      item("20일 연율화 변동성",Number.isFinite(q.volatility)?format(q.volatility,2)+"%":"—")].join("")+"</dl></article>";
}
const panels=[{top:30,base:184,label:"주가 (원)"},{top:215,base:276,label:"거래량 (주)"},{top:306,base:367,label:"코스피 (포인트)"}];
function scale(values,panel,pad=.06){
  const valid=values.filter(Number.isFinite);
  const low=valid.length?Math.min(...valid):0,high=valid.length?Math.max(...valid):1;
  const space=(high-low||1)*pad, floor=low-space, ceiling=high+space;
  return {low:floor,high:ceiling,y:value=>panel.base-(value-floor)/(ceiling-floor||1)*(panel.base-panel.top)};
}
function drawChart(target){
  rows=selected.prices.slice(-period);
  const w=834/rows.length;
  plot=rows.map((_,i)=>78+(i+.5)*w);
  const maKeys=[["useMA20","ma20_raw","#f0cb8b"],["useMA60","ma60_raw","#a3bbff"]].filter(([id])=>$(id).checked);
  const prices=scale(rows.flatMap(q=>[q.low,q.high,...maKeys.map(([,k])=>q[k])]),panels[0]);
  const volumes=scale([0,...rows.map(q=>q.volume)],panels[1],0);
  const market=scale(rows.map(q=>q.adj_m),panels[2]);
  const path=(key,coords)=>{
    let started=false;
    return rows.map((r,i)=>{
      if(!Number.isFinite(r[key])){started=false;return "";}
      const point=(started?"L":"M")+plot[i].toFixed(2)+" "+coords.y(r[key]).toFixed(2);
      started=true;return point;
    }).join(" ");
  };
  const axes=[prices,volumes,market].map((coords,i)=>{
    const p=panels[i];
    return '<text x="78" y="'+(p.top-8)+'">'+p.label+'</text>'+Array.from({length:i===0?5:3},(_,step)=>{
      const count=i===0?4:2;
      const v=coords.low+(coords.high-coords.low)*step/count, y=coords.y(v);
      return '<line class="gridline" x1="78" x2="912" y1="'+y+'" y2="'+y+'"/><text x="69" text-anchor="end" y="'+(y+4)+'">'+format(v,i===2?2:0)+'</text>';
    }).join("");
  }).join("");
  const candleWidth=Math.max(1,Math.min(10,w*.65));
  const candles=rows.map((q,i)=>{
    const color=q.close>=q.open?"#76dac7":"#849fff", x=plot[i];
    const wick='<line x1="'+x+'" x2="'+x+'" y1="'+prices.y(q.high)+'" y2="'+prices.y(q.low)+'" stroke="'+color+'"/>';
    return wick+'<rect x="'+(x-candleWidth/2)+'" y="'+Math.min(prices.y(q.open),prices.y(q.close))+'" width="'+candleWidth+'" height="'+Math.max(1,Math.abs(prices.y(q.open)-prices.y(q.close)))+'" fill="'+color+'"/>';
  }).join("");
  const bars=rows.map((q,i)=>'<rect x="'+(plot[i]-candleWidth/2)+'" y="'+volumes.y(q.volume)+'" width="'+candleWidth+'" height="'+(panels[1].base-volumes.y(q.volume))+'" fill="'+(q.close>=q.open?"#408d84":"#526da8")+'"/>').join("");
  const averages=maKeys.map(([,key,color])=>'<path d="'+path(key,prices)+'" stroke="'+color+'"/>').join("");
  const indexes=[...new Set([0,.25,.5,.75,1].map(f=>Math.round((rows.length-1)*f)))];
  $("chartAxis").innerHTML=indexes.map(i=>'<button type="button" data-index="'+i+'" style="left:'+(100*(i+.5)/rows.length)+'%" aria-label="'+rows[i].date+'">'+rows[i].date.slice(5)+'</button>').join("");
  $("marketSvg").innerHTML='<title id="chartTitle">'+escapeHtml(selected.name+" 주가, 거래량, 코스피")+'</title>'+axes+candles+bars+averages+'<path d="'+path("adj_m",market)+'" stroke="#a3bbff"/><line id="quoteCursor" class="crosshair" x1="0" x2="0" y1="30" y2="367"/>';
  $("chartDate").max=String(rows.length-1);
  $("chartCalendar").min=rows[0].date;
  $("chartCalendar").max=rows.at(-1).date;
  $("rangeReadout").textContent=rows[0].date+" ~ "+rows.at(-1).date+" · "+rows.length+"개 일봉 · 종목 OHLC는 원가격 · 거래일을 선택하면 위에 정확한 값이 표시됩니다.";
  setFocus(Number.isInteger(target)&&target>=0?target:rows.length-1);
}
function setFocus(index){
  if(!rows.length||!Number.isFinite(index))return;
  focus=Math.max(0,Math.min(rows.length-1,index));
  const q=rows[focus];
  const cursor=$("quoteCursor");
  cursor.setAttribute("x1",plot[focus]);
  cursor.setAttribute("x2",plot[focus]);
  $("chartDate").value=String(focus);
  $("chartCalendar").value=q.date;
  $("prevDay").disabled=focus===0;
  $("nextDay").disabled=focus===rows.length-1;
  $("chartAxis").querySelectorAll("button").forEach(button=>{
    if(Number(button.dataset.index)===focus)button.setAttribute("aria-current","date");
    else button.removeAttribute("aria-current");
  });
  $("chartDate").setAttribute("aria-valuetext",q.date+" 종가 "+money(q.close));
  $("quoteReadout").innerHTML=[item("거래일",q.date),item("시가",money(q.open)),item("고가",money(q.high)),
    item("저가",money(q.low)),item("종가",money(q.close)),item("전일 대비",pct(q.daily)),item("거래량",format(q.volume)+"주"),
    item("코스피",point(q.adj_m)),item("MA20",money(q.ma20_raw)),item("MA60",money(q.ma60_raw))
  ].join("");
}
$("chartAxis").addEventListener("click",event=>{
  const button=event.target.closest("[data-index]");
  if(button)setFocus(Number(button.dataset.index));
});
$("chartCalendar").addEventListener("change",event=>{
  const date=event.target.value;
  if(!date||!rows.length)return;
  const next=rows.findIndex(row=>row.date>=date);
  setFocus(next<0?rows.length-1:next>0&&rows[next].date!==date?next-1:next);
});
$("prevDay").addEventListener("click",()=>setFocus(focus-1));
$("nextDay").addEventListener("click",()=>setFocus(focus+1));
document.querySelector("main").addEventListener("click",event=>{
  const link=event.target.closest('a[href^="#"]');
  if(!link)return;
  const entry=$(link.hash.slice(1));
  const details=entry?.closest("details");
  if(details)details.open=true;
});
$("reportMeta").textContent=(data.data_mode==="snapshot"?"저장 자료 재현 · 수집 "+(data.research_collected_at||""):"브리핑 생성 · "+(data.generated_at||""));
showMacro();
showFooter();
if(stocks.length)changeStock(stocks[0].code);
else $("stockSummary").innerHTML="<h2>표시할 시세가 없습니다.</h2>";
