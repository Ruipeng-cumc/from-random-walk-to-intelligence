const fs=require('fs'),{dx,dy,key,state}=require('./engine.js');
const {episodes,ref}=require('./reference.json'),turns=fs.readFileSync('turns.bin');
const models=['Radius','Heading','Memory'],q=[52,409,3272].map(n=>Array(n*3).fill(0)),data={};
function save(n){data[n]=q.map(row=>row.map(v=>+v.toFixed(9)))}
save(0); let pos=0;
episodes.forEach((ep,i)=>{
 let h=ep.heading-1,x=0,y=0,seen=new Set([0]),s=state(x,y,h,seen),entry=null,count=0;
 for(let j=1;j<=ep.steps;j++){
  let a=turns[pos++];h=(h+a+3)%4;x+=dx[h];y+=dy[h];
  let k=key(x,y),r=x*x+y*y;
  if(r>=9025&&r<=11025){entry??=j;if(!seen.has(k))count++}
  seen.add(k);
  let next=state(x,y,h,seen);
  for(let m=0;m<3;m++){
   const table=q[m],p=s[m]*3+a,l=next[m]*3;
   const goal=j===ep.steps?(ep.success?100:-1):-1+Math.max(table[l],table[l+1],table[l+2]);
   table[p]+=.1*(goal-table[p]);
  }
  s=next;
 }
 if(entry!==ep.first_entry||count!==ep.unique_ring_positions)throw Error('path '+i+' '+entry+' '+count+' '+JSON.stringify(ep))
 if([1,5,10,25,50,75,100,150,200,250,300,400,500,600,700,800,900,1000].includes(i+1))save(i+1)
});
for(let m of [1,2]){
 let diff=Math.max(...ref[models[m]].flat().map((v,i)=>Math.abs(v-q[m][i])));
 console.log(models[m],diff);if(!(diff<1e-8))throw Error('Q mismatch')
}
fs.writeFileSync('tables.json',JSON.stringify(data));
