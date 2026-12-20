const dx=[0,1,0,-1],dy=[1,0,-1,0],key=(x,y)=>x*65536+y;
function state(x,y,h,seen){
 const r=Math.sqrt(x*x+y*y), b=Math.min(50,Math.floor(r/6));
 const t=(Math.floor(Math.atan2(x*dy[h]-y*dx[h],x*dx[h]+y*dy[h])/(Math.PI/4)+.5)+8)%8;
 let mask=0;
 for(let j=3;j<=5;j++){const k=(h+j)%4;mask=mask*2+seen.has(key(x+dx[k],y+dy[k]))}
 const a=r?1+b*8+t:0;
 return [r?1+b:0,a,a*8+mask];
}
if(typeof module!=='undefined')module.exports={dx,dy,key,state};

