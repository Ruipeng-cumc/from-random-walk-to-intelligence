const $=id=>document.getElementById(id),C=document.querySelector('canvas'),g=C.getContext('2d');
const pool=[],levels=Object.keys(tables),buttons=[...$('agents').children];
for(let x=-105;x<=105;x++)for(let y=-105;y<=105;y++)if(x*x+y*y>=9025&&x*x+y*y<=11025)pool.push([x,y]);
function generator(s){return ()=>{s=(Math.imul(s,1664525)+1013904223)>>>0;return s/4294967296}}
let seed=9120,model=2,stars,path,t=0,playing=false,last=0;
function simulate(){
 let rng=generator(seed),p=pool.slice(),h=Math.floor(rng()*4);
 stars=[];for(let i=0;i<50;i++)stars.push(...p.splice(Math.floor(rng()*p.length),1));
 stars.length=+$('stars').value;
 const goals=new Set(stars.map(([x,y])=>key(x,y))),seen=new Set([0]),q=tables[levels[$('epoch').value]][model-1];
 let x=0,y=0,unique=0,entry=0,max=124;
 path=[{x,y,unique,entry,max}];
 for(let i=1;i<=10000;i++){
  let u=rng(),a=Math.floor(3*u);
  if(model){
   let j=state(x,y,h,seen)[model-1]*3;
   let values=q.slice(j,j+3),top=Math.max(...values),w=values.map(v=>Math.exp((v-top)/(model===1?20:10)));
   u*=w[0]+w[1]+w[2];a=u<w[0]?0:u<w[0]+w[1]?1:2;
  }
  h=(h+a+3)%4;x+=dx[h];y+=dy[h];
  let r=Math.sqrt(x*x+y*y),k=key(x,y),hit=goals.has(k);
  if(r>=95&&r<=105){entry||=i;if(!seen.has(k))unique++}
  max=Math.max(max,Math.abs(x)+8,Math.abs(y)+8);
  seen.add(k);path.push({x,y,unique,entry,max,hit});if(hit)break;
 }
}
function draw(){
 const i=Math.min(Math.floor(t),path.length-1),d=path[i],scale=700/d.max;
 if(i===path.length-1)playing=false;
 $('seek').value=i;$('play').textContent=playing?'\u2161 Pause':i===path.length-1?'\u21bb Replay':'\u25b6 Play';
 $('status').textContent='\u25cf '+(d.hit?'STAR FOUND':i===10000?'TIME LIMIT':playing?'SEARCHING':'PAUSED');
 $('metrics').innerHTML=['Step','Radius','First entry','Ring cells visited'].map((s,k)=>'<div>'+s+'<b>'+[i.toLocaleString('en-US'),Math.hypot(d.x,d.y).toFixed(1),d.entry||'\u2014',d.unique][k]+'</b></div>').join('');
 g.setTransform(1,0,0,1,700,700);g.clearRect(-700,-700,1400,1400);
 function circle(x,y,r,color,w=0){
  g.beginPath();g.arc(x*scale,-y*scale,r,0,7);
  if(w){g.strokeStyle=color;g.lineWidth=w;g.stroke()}else{g.fillStyle=color;g.fill()}
 }
 let sky=generator(233);for(let j=0;j<630;j++)circle((sky()*2-1)*d.max,(sky()*2-1)*d.max,sky()*1.9,'#d8f3ff66');
 circle(0,0,100*scale,'#f3c27327',10*scale);
 for(let r of [25,50,75,95,105])circle(0,0,r*scale,r>=95?'#ebca837d':'#80c9d133',2);
 g.setLineDash([5,13]);g.strokeStyle='#8cbccc55';g.beginPath();
 for(let j=0;j<8;j++){g.moveTo(0,0);g.lineTo(119*scale*Math.cos(j*Math.PI/4),119*scale*Math.sin(j*Math.PI/4))}g.stroke();g.setLineDash([]);
 g.fillStyle='#91b6be';g.font='26px Consolas';g.fillText('50',8,-50*scale-6);g.fillText('100',8,-106*scale-6);
 g.lineWidth=5;g.lineJoin='round';g.strokeStyle='#70ebcf';g.beginPath();g.moveTo(0,0);
 for(let j=1;j<=i;j++)g.lineTo(path[j].x*scale,-path[j].y*scale);
 g.stroke();circle(0,0,8,'white');
 for(let [x,y] of stars){
  g.save();g.translate(x*scale,-y*scale);g.beginPath();
  for(let j=0;j<8;j++){let r=j%2?5:18;g.lineTo(r*Math.cos(j*Math.PI/4),r*Math.sin(j*Math.PI/4))}
  g.closePath();g.fillStyle='#ffda87';g.shadowColor='#ffbf4d';g.shadowBlur=19;g.fill();g.restore()
 }
 circle(d.x,d.y,24,d.hit?'#ffc44955':'#83ffe555');circle(d.x,d.y,12,'white');circle(d.x,d.y,7,d.hit?'#f29f19':'#138876');
}
function update(fresh=false){
 buttons.forEach((b,k)=>{b.classList.toggle('on',k===model);b.setAttribute('aria-pressed',k===model)});
 $('hint').textContent=['Uniform turns. No training or learned values.','Uses only the distance from the origin.','Adds the angle between its heading and the outward radius.','Adds three flags for visits to the left, forward and right cells.'][model];
 $('epoch').disabled=!model;$('ep').textContent=model?levels[$('epoch').value]:'N/A';$('ns').textContent=$('stars').value;
 $('seed').textContent='SEED '+seed+' \u21bb';simulate();
 $('seek').max=path.length-1;t=fresh?0:Math.min(t,path.length-1);draw();
}
function animate(now){
 if(playing){t+=Math.min(100,now-last)*$('speed').value/1000;draw()}
 last=now;requestAnimationFrame(animate)
}
buttons.forEach((b,i)=>b.onclick=()=>{model=i;update()});
$('play').onclick=()=>{if(t>=path.length-1)t=0;playing=!playing;draw()};
$('reset').onclick=()=>{playing=false;t=0;draw()};
$('seek').oninput=e=>{playing=false;t=+e.target.value;draw()};
$('epoch').oninput=$('stars').oninput=()=>update();
$('new').onclick=$('seed').onclick=()=>{seed=crypto.getRandomValues(new Uint32Array(1))[0];playing=true;update(true)};
$('epoch').max=levels.length-1;update();t=Math.floor((path.length-1)*.87);draw();requestAnimationFrame(animate);
