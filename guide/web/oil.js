$(function () {
 const root=document.getElementById('shiny-tab-div');
 const el=s=>document.getElementById('oil'+s);
 const tabs=$(root).find('.nav-tabs').first().find('a[data-toggle="tab"]');
 const steps=Array.from(root.querySelectorAll('.portfolio-step,.analysis-step'));
 const guide=el('Guide');
 const tips=[
  'กด “กรอกตัวอย่าง 12 ตัว” แล้วดูชื่อย่อในช่องเดียวกับที่ใช้พิมพ์หุ้นเอง',
  'กด “จัดกลุ่มตัวอย่าง” แล้วตรวจว่า XOM, CVX และ SHEL อยู่ในกลุ่มที่จะลด ส่วนอีก 9 ตัวอยู่ในกลุ่มถือไว้',
  'เลือกปีที่อยากลอง หรือใช้ทั้งช่วง แล้วกดดึงผลตอบแทนย้อนหลัง ทั้งสองพอร์ตจะใช้วันเดียวกัน',
  'เลือก “แบ่งเท่ากัน” แล้วคำนวณน้ำหนัก เงินตั้งต้น 1,200,000 บาทจะแบ่งเป็นหุ้นละ 100,000 บาท',
  'เลือกวิธีลดหุ้นได้ทั้งสามแบบ ถ้าทยอยลดให้เลือกวันสิ้นสุดและตรวจค่าที่กำหนดไว้ จากนั้นกด “คำนวณน้ำหนักหลังลดหุ้น”',
  'เลือก Dime! หรือ Webull แล้วกดคำนวณ ดูแถวปลายทางสุทธิของแต่ละแผน เปลี่ยนโบรกเกอร์แล้วกดคำนวณซ้ำได้',
  'ใช้สองพอร์ตจากขั้น 6 ได้เลย ลองตั้งทั้งสองช่องเป็น 20 วัน แล้วกด “คำนวณเสถียรภาพ” เพื่อดูว่าพอร์ตเปลี่ยนไปอย่างไร',
  'เลือกวันที่ปรับพอร์ต แล้วกด “คำนวณเครือข่าย” รอบสุดท้ายทุกแผนจะเหลือหุ้นน้ำมัน 0% ลองเปิดกราฟชุดที่ 2 เพื่อดูน้ำหนักก่อนถึงวันสิ้นสุด'
 ];
 const doneTips=[
  'ตรวจรายชื่อหุ้นแล้วกดยืนยัน เพื่อส่งต่อไปจัดกลุ่ม',
  'ดูคอลัมน์ Status ในตารางด้านล่าง Divest คือหุ้นที่จะลด ส่วน Invest คือหุ้นที่รับเงินไปลงทุนต่อ',
  'อ่านตารางทีละแถว แต่ละแถวคือหนึ่งวัน ค่า 0.01 หมายถึงบวก 1% ในวันนั้น',
  'ดูน้ำหนัก 0.083333 ต่อหุ้น สามบริษัทน้ำมันรวมกันคิดเป็น 25% หรือ 300,000 บาท',
  'ดู XOM, CVX และ SHEL ในแต่ละรอบ ตรวจวันเริ่มลดและน้ำหนักรอบสุดท้ายใต้ตาราง แล้วยืนยันไปเทียบพอร์ต',
  'ดูเงินปลายทางสุทธิและค่าซื้อขายของทั้งสองพอร์ต แล้วยืนยันเพื่อดูเสถียรภาพโดยไม่ต้องอัปโหลดไฟล์',
  'สองพอร์ตจะแสดงกลุ่มเดียว ลองเลือก “ความผันผวน” ที่กราฟเส้นด้านล่าง ดูช่วงที่เส้นแยกจากกัน แล้วกดยืนยันไปดูเครือข่าย',
  'เทียบหมายเลขหุ้นกับน้ำหนักใต้กราฟ วงกลมขอบประคือหุ้นที่น้ำหนักเป็นศูนย์ กดจบไกด์เพื่อเก็บผลไว้ หรือลองวิธีอื่นโดยใช้หุ้นชุดเดิม'
 ];
 let active=false, current=0, grouped=false;
 const last=steps.length-1;
 const completed=steps.map(()=>false);
 const actions=['add','subesg','subtime','subweight','subdiv','subcomp','subclust','subgdate1'];
 const run=i=>document.getElementById(actions[i]);
 const next=i=>steps[i].querySelector('.step-next');
 const status=i=>steps[i].querySelector('.step-status');
 const money=n=>n.toLocaleString('en-US',{maximumFractionDigits:0});
 const percent=n=>(100*n).toFixed(2)+'%';
 const note=s=>'<div class="oilExplain">'+s+'</div>';
 function table(head,rows){
  const row=(r,tag)=>'<tr>'+r.map(x=>'<'+tag+'>'+x+'</'+tag+'>').join('')+'</tr>';
  return '<table><thead>'+row(head,'th')+'</thead><tbody>'+rows.map(r=>row(r,'td')).join('')+'</tbody></table>';
 }
 function plot(r){
  const series=[r.original,r.reduced].map(o=>[r.capital,...o.path]);
  const hi=Math.max(...series.flat()),lo=Math.min(...series.flat());
  const y=v=>12+144*(hi-v)/(hi-lo);
  let graph='<svg role="img" aria-label="มูลค่าพอร์ตระหว่างช่วงทดสอบ หน่วยล้านบาท" viewBox="0 0 530 194">';
  for(const n of [hi,(lo+hi)/2,lo])graph+='<path stroke="#ccdce8" d="M55 '+y(n)+'h465"/><text x="49" y="'+(y(n)+5)+'" font-size="14" text-anchor="end">'+(n/1e6).toFixed(2)+'</text>';
  series.forEach((values,i)=>{
   graph+='<polyline stroke="'+(i?'#007364':'#4457bf')+'" stroke-dasharray="'+(i?'none':'5 3')+'" fill="none" stroke-width="2" points="'+values.map((v,j)=>(55+j*465/(values.length-1)).toFixed(2)+','+y(v).toFixed(2)).join(' ')+'"/>';
  });
  return '<b style="color:#4457bf">┄ พอร์ตเดิม</b>　<b style="color:#007364">━ หลังลดหุ้น</b>　(ล้านบาท)'+graph+'<text x="55" y="183" font-size="14">เริ่ม</text><text x="520" y="183" text-anchor="end" font-size="14">'+r.last+'</text></svg>';
 }
 function result(r){
  const a=r.original,b=r.reduced,d=b.end-a.end;
  const label={dime:'Dime!',webull:'Webull Thailand',none:'ไม่หักค่าธรรมเนียม'};
  const rows=['dime','webull'].flatMap(k=>{
   const [x,y]=r.totals[k];
   return [[label[k]+' · ค่าซื้อขาย',money(x.fees),money(y.fees)],[label[k]+' · สุทธิ',money(x.end),money(y.end)]];
  });
  return note(label[r.broker]+'<br><b>หลังลดหุ้น เงินปลายทาง'+(d>=0?'มาก':'น้อย')+'กว่า '+money(Math.abs(d))+' บาท</b><br>'+r.first+' ถึง '+r.last+' · '+money(r.days)+' วันซื้อขาย')+
   '<b>เทียบสองโบรกเกอร์ (บาทโดยประมาณ)</b>'+table(['รายการ','พอร์ตเดิม','หลังลดหุ้น'],rows)+
   '<h4>รายละเอียด · '+label[r.broker]+'</h4>'+table(['ผลทดสอบ','พอร์ตเดิม','หลังลดหุ้น'],[
    ['เงินเริ่มต้น (บาท)',money(r.capital),money(r.capital)],
    ['ปลายทางก่อนหัก (บาท)',money(a.grossEnd),money(b.grossEnd)],
    ['ค่าซื้อขายวันแรก',money(a.firstFee),money(b.firstFee)],
    ['ค่าซื้อขายรวม (บาท)',money(a.fees),money(b.fees)],
    ['ปลายทางสุทธิ (บาท)',money(a.end),money(b.end)],
    ['ผลตอบแทนสุทธิ',percent(a.ret),percent(b.ret)],
    ['ลงจากยอดมากสุด',percent(Math.abs(a.draw)),percent(Math.abs(b.draw))],
    ['ผันผวนต่อปี',percent(a.vol),percent(b.vol)]])+
   '<small>ค่าซื้อขายรวมมีค่าซื้อขายวันแรกอยู่แล้ว ส่วนต่างของเงินปลายทางยังรวมผลจากการที่เงินที่จ่ายเป็นค่าธรรมเนียมไม่ได้ลงทุนต่อ กราฟและความเสี่ยงคิดหลังหักค่าธรรมเนียม</small><p>ลงจากยอดมากสุด คือช่วงที่เงินหายไปมากที่สุดจากจุดสูงสุดก่อนหน้า ยิ่งน้อยยิ่งดี</p>'+plot(r)+
   '<small>คำนวณผลตอบแทนสกุลดอลลาร์จากราคาปิดปรับปรุง สมมติค่าเงินคงที่ ซื้อเศษหุ้นได้ ไม่รวมภาษี ส่วนต่างราคาซื้อขาย หรือค่าขั้นต่ำ ความผันผวนคิดจากส่วนเบี่ยงเบนมาตรฐานรายวัน × √252 ผลย้อนหลังไม่รับประกันอนาคตและไม่ได้วัดการปล่อยคาร์บอน</small>';
 }
 function highlight(button,text){
  root.querySelectorAll('.oilFocus').forEach(x=>x.classList.remove('oilFocus'));
  if(!active)return;
  el('Tip').textContent=text;
  if(button)button.classList.add('oilFocus');
 }
 function refresh(){
  steps.forEach((step,i)=>{
   const b=next(i);
   b.disabled=active && !completed[i];
   b.hidden=i===last && !active;
   b.textContent=i===last?'จบไกด์ · ใช้หน้านี้ต่อ':(active?'ยืนยัน → ':'ไปยัง ')+tabs.eq(i+1).text().trim();
   const hint=status(i).querySelector('.guide-reading');
   if(hint)hint.hidden=!active;
  });
  el('Retry').hidden=!completed[5];
  el('Launch').hidden=active;guide.hidden=!active;
  if(!active){
   highlight(null,'');
   el('Start').textContent=completed.some(Boolean)?'เปิดไกด์ในขั้นนี้':'เริ่มไกด์ทีละขั้น';
   return;
  }
  steps[current].querySelector('.step-assist').appendChild(guide);
  el('Progress').textContent='ไกด์หุ้นน้ำมัน · '+(current+1)+' / '+steps.length;
  el('Track').firstElementChild.style.width=(current+1)*100/steps.length+'%';
  if(current===1 && grouped && !completed[1]){
   highlight(run(1),'ตรวจกลุ่มที่ถือไว้และกลุ่มที่จะลด แล้วกด “สรุปการจัดกลุ่ม”');
   return;
  }
  if(current>=5){
   const source=document.getElementById(['compareSource','op2Source','op3Source'][current-5]);
   if(source.value!=='current'){
    highlight(source,'เลือกแหล่งข้อมูลจากขั้นก่อนหน้าเพื่อทำไกด์ต่อ หรือปิดไกด์หากต้องการใช้ไฟล์ CSV ของคุณเอง');
    return;
   }
  }
  const target=[document.getElementById('fillTickers'),el('Group')][current] || run(current);
  highlight(completed[current]?next(current):target,completed[current]?doneTips[current]:tips[current]);
 }
 function select(i){
  if(i<0||i>last)return;
  if(active && i>=5)$('#'+['compareSource','op2Source','op3Source'][i-5]).filter(function(){return this.value!=='current'}).val('current').trigger('change');
  current=i;tabs.eq(i).tab('show');refresh();
  root.scrollIntoView({block:'start'});
  $(window).trigger('resize');
 }
 function invalidate(i,resetSource=false){
  if(resetSource && i<=5 && steps[5].classList.contains('has-result')){
   Shiny.setInputValue('portfolioReset',i,{priority:'event'});
  }
  for(let j=i;j<steps.length;j++){
   completed[j]=false;
   if(steps[j].classList.contains('has-result')) status(j).textContent='ข้อมูลเปลี่ยนแล้ว กดคำนวณอีกครั้งเพื่อดูผลใหม่';
   steps[j].classList.remove('has-result');
  }
  if(i<=5)el('Output').replaceChildren();
  refresh();
 }
 function finish(){
  active=false;refresh();
  root.scrollIntoView({block:'start'});
 }
 function start(fromHome){
  $('a[href="#shiny-tab-div"]').tab('show');
  document.body.classList.remove('sidebar-open');
  const tabIndex=tabs.index(tabs.filter(function(){return this.parentElement.classList.contains('active')}));
  const missing=completed.indexOf(false);
  active=true;
  select(fromHome || tabIndex<0 || tabIndex>last ? 0 : Math.min(tabIndex,missing<0?last:missing));
 }
 el('Start').onclick=()=>start(false);el('Home').onclick=()=>start(true);
 el('Exit').onclick=finish;
 el('Retry').onclick=()=>{
  select(4);
  highlight(document.getElementById('rate'),'เลือกวิธีลดหุ้นอีกแบบ แล้วคำนวณใหม่ได้เลย ไกด์จะใช้หุ้น ช่วงเวลา และพอร์ตเดิมจากขั้น 1–4');
 };
 tabs.on('click.guide',function(e){
  const dest=tabs.index(this);
  if(active && (completed.slice(0,dest).includes(false) || dest>current)){
   e.preventDefault();e.stopImmediatePropagation();
   el('Tip').textContent=completed[current]?'กดยืนยันใต้ตารางเพื่อไปขั้นต่อไป หรือปิดไกด์เพื่อเปลี่ยนแท็บเอง':tips[current];
  }
 });
 tabs.on('shown.bs.tab',function(){
  const i=tabs.index(this);
  if(i<=last){current=i;refresh()}
 });
 steps.forEach((s,i)=>{
  next(i).onclick=()=>i===last?finish():select(i+1);
  const prev=s.querySelector('.step-prev');
  if(prev)prev.onclick=()=>select(i-1);
  run(i).addEventListener('click',e=>{
   if(i>=6 && !active)return;
   if(active && i>=5 && $(['#compareSource','#op2Source','#op3Source'][i-5]).val()!=='current'){
    e.preventDefault();e.stopImmediatePropagation();refresh();return;
   }
   if(i>=2 && !(i===5 && $('#compareSource').val()==='files')){
    const missing=steps.slice(1,i).findIndex(step=>!step.classList.contains('has-result'));
    if(missing!==-1){
     e.stopImmediatePropagation();e.preventDefault();
     status(i).textContent='กรุณาทำขั้น '+(missing+2)+' ให้เสร็จก่อน เพื่อใช้ผลล่าสุด';
     return;
    }
   }
   invalidate(i,true);
   status(i).textContent=i>=6?'':'กำลังทำงาน…';
   if(active && i<6)highlight(null,'รอผลจาก DivFolio ก่อนยืนยันขั้นนี้');
  },true);
 });
 $('#fillTickers').on('click',()=>{
  $('#ticker_sel').val(document.getElementById('fillTickers').dataset.symbols).trigger('input').trigger('change');
  highlight(run(0),'ตรวจชื่อย่อในช่อง แล้วกด “เพิ่มหุ้น” เพื่อใส่หุ้นในพอร์ตจริงของหน้านี้');
 });
 $('#oilGroup').on('click',()=>{
  grouped=true;invalidate(1,true);
  highlight(run(1),'ตรวจกลุ่มให้ครบ 9 ตัวที่ถือไว้และ 3 ตัวที่จะลด จากนั้นกด “สรุปการจัดกลุ่ม”');
 });
 $('#ticker_sel').on('input',()=>{invalidate(0,true);highlight(run(0),'กดเพิ่มหุ้นเพื่อบันทึกรายชื่อในขั้นนี้')});
 $('#oilYear').on('change',()=>invalidate(2,true));
 $('#stdate,#enddate').on('changeDate change',function(e){
  invalidate(2,true);
  if(e.originalEvent && e.originalEvent.isTrusted)$('#oilYear').val('custom').trigger('change');
 });
 $('#reb,#tau,#oilFee').on('input',function(){invalidate(this.id==='oilFee'?5:3,true)});
 $('#type,#limselect,#rate,#lastdate,#localAssets,#oilBroker,#oilFree,#compareSource').on('change',function(){
  const i=steps.indexOf(this.closest('.portfolio-step'));
  if(i>=0 && (i!==4 || this.id!=='lastdate' || $('#rate').val()!=='0'))invalidate(i,true);
 });
 $('#inter,#source,#divt').on('sortupdate',()=>{
  if(current===1){grouped=true;invalidate(1,true)}
 });
 $('#m,#a').on('input',()=>invalidate(4,true));
 $('#rate,#lastdate,#m,#a').on('input change',()=>$('#plot4divpreview').hide());
 $('#subdivpreview').on('click',()=>$('#plot4divpreview').show());
 $('#op2Source,[id="tau.op2"],[id="sept.op2"]').on('input change',()=>invalidate(6));
 $('#op3Source,#gdate1').on('change',()=>invalidate(7));
 Shiny.addCustomMessageHandler('grouped',value=>{grouped=value;refresh()});
 Shiny.addCustomMessageHandler('portfolioWarning',msg=>{
  status(current).textContent=msg;refresh();
 });
 Shiny.addCustomMessageHandler('portfolioDone',r=>{
  const i=r.step-1;
  invalidate(i);
  completed[i]=r.example;
  status(i).textContent=r.text;
  if(i>=5 && r.example){
   const hint=document.createElement('span');
   hint.className='guide-reading';
   hint.textContent=' · '+doneTips[i];
   status(i).appendChild(hint);
  }
  steps[i].classList.add('has-result');
  if(i===5)el('Output').innerHTML=r.result?result(r.result):'';
  refresh();
  if(active && current===i && !r.example)el('Tip').textContent='ขั้นนี้ยังต่างจากโจทย์ตัวอย่าง ปิดไกด์เพื่อใช้ค่าของคุณเองได้ หรือ '+tips[i];
  if(active && current===i && i>=5){
   const output=[el('Output'),document.getElementById('op2hm'),document.getElementById('op3.1')][i-5];
   requestAnimationFrame(()=>{
    if(current===i && output.childElementCount)output.scrollIntoView({block:'start'});
   });
  }
  $(window).trigger('resize');
 });
 const enable=()=>{el('Start').disabled=false;el('Home').disabled=false};
 $(document).on('shiny:connected',enable);
 if(Shiny.initializedPromise)Shiny.initializedPromise.then(enable);
 root.querySelectorAll('details').forEach(x=>x.addEventListener('toggle',()=>$(window).trigger('resize')));
 refresh();
});
