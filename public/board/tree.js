// The board on the home page: a draggable chalk tree. Click a topic to open it, drag any node, and it springs back.
// Nodes come from src/data/board.ts (window.BOARD). Only finished posts have a link.
(()=>{const D={c:window.BOARD||[]};
const C={w:'#ECECE6',y:'#F2D16B',r:'#F0948A',g:'#8E8E87'};
const svg=document.getElementById('ct'),LK=document.getElementById('lk'),ND=document.getElementById('nd'),NS='http://www.w3.org/2000/svg',FS=17,ROW=40;
let all=[],vb={x:0,y:0,w:800,h:500},drag=null;
const col=n=>n.o?C.g:n.a?C.r:/\?$/.test(n.n)?C.y:C.w;
const label=n=>n.a?'⇒ '+n.n:n.href?n.n+'  →':n.n+(n.c&&!n.open?'  ('+n.c.length+')':'');
function measure(txt,it,b){const t=document.createElementNS(NS,'text');t.setAttribute('font-size',FS);if(it)t.setAttribute('font-style','italic');if(b)t.setAttribute('font-weight','600');t.textContent=txt;ND.appendChild(t);const w=t.getBBox().width;t.remove();return w;}
function vis(n,d,out,par){n.d=d;n.p=par;out.push(n);if(n.c&&n.open)n.c.forEach(k=>vis(k,d+1,out,n));return out;}
function layout(){const old=new Set(all);all=[];D.c.forEach(k=>vis(k,0,all,null));
all.forEach(n=>n.w=measure(label(n),n.a,n.d===0));
const maxD=Math.max(...all.map(n=>n.d)),cw=[],cx=[0];
for(let d=0;d<=maxD;d++){cw[d]=Math.max(...all.filter(n=>n.d===d).map(n=>(n.a?0:12)+n.w));if(d<maxD)cx[d+1]=cx[d]+cw[d]+46;}
let yi=0;(function lay(list){list.forEach(n=>{if(n.c&&n.open){lay(n.c);n.ty=(n.c[0].ty+n.c[n.c.length-1].ty)/2;}else{n.ty=yi*ROW;yi++;}n.tx=cx[n.d];});})(D.c);
all.forEach(n=>{if(!old.has(n)||n.x===undefined){if(n.p&&n.p.x!==undefined){n.x=n.p.x;n.y=n.p.y;}else{n.x=n.tx;n.y=n.ty;}n.vx=0;n.vy=0;}});
draw();}
function draw(){LK.innerHTML='';ND.innerHTML='';
all.forEach(n=>{if(!n.p)return;const l=document.createElementNS(NS,'line');const g=n.o||n.p.o;l.setAttribute('stroke',g?C.g:'#CFCFC8');l.setAttribute('stroke-width','1.6');l.setAttribute('stroke-linecap','round');if(g)l.setAttribute('stroke-dasharray','5 6');l.setAttribute('opacity','.85');LK.appendChild(l);n.ln=l;});
all.forEach(n=>{const g=document.createElementNS(NS,'g');g.setAttribute('class','nd');const c=col(n),has=!!n.c;
const hit=document.createElementNS(NS,'rect');hit.setAttribute('x',-9);hit.setAttribute('y',-14);hit.setAttribute('width',n.w+26);hit.setAttribute('height',28);hit.setAttribute('fill','transparent');g.appendChild(hit);
const d=document.createElementNS(NS,'circle');d.setAttribute('r',has?5:3.6);d.setAttribute('fill',has&&!n.open?'#232625':c);d.setAttribute('stroke',c);d.setAttribute('stroke-width','1.6');g.appendChild(d);
const t=document.createElementNS(NS,'text');t.setAttribute('x',12);t.setAttribute('y',5.5);t.setAttribute('font-size',FS);t.setAttribute('fill',c);if(n.d===0)t.setAttribute('font-weight','600');if(n.a)t.setAttribute('font-style','italic');if(n.href){t.setAttribute('text-decoration','underline');g.setAttribute('class','nd link');const ti=document.createElementNS(NS,'title');ti.textContent='Open the post';g.appendChild(ti);}t.textContent=label(n);g.appendChild(t);
g.addEventListener('pointerdown',e=>{e.stopPropagation();const p=pt(e);drag={n,ox:n.x-p.x,oy:n.y-p.y,sx:e.clientX,sy:e.clientY,mv:false};svg.setPointerCapture(e.pointerId);});
ND.appendChild(g);n.el=g;});}
function pt(e){const m=svg.getScreenCTM().inverse(),p=svg.createSVGPoint();p.x=e.clientX;p.y=e.clientY;return p.matrixTransform(m);}
svg.addEventListener('pointermove',e=>{if(!drag)return;if(Math.abs(e.clientX-drag.sx)+Math.abs(e.clientY-drag.sy)>4)drag.mv=true;if(!drag.mv)return;const p=pt(e);drag.n.x=p.x+drag.ox;drag.n.y=p.y+drag.oy;drag.n.vx=drag.n.vy=0;});
svg.addEventListener('pointerup',()=>{if(!drag)return;const {n,mv}=drag;drag=null;if(!mv&&n.href){if(window.dispatchEvent(new CustomEvent("board:open",{detail:n.href,cancelable:true})))location.href=n.href;return;}if(!mv&&n.c){const sib=n.p?n.p.c:D.c;const shut=k=>{k.open=0;(k.c||[]).forEach(shut);};if(n.open)shut(n);else{sib.forEach(k=>{if(k!==n)shut(k);});n.open=1;}layout();}});
function step(){if(!svg.getBoundingClientRect().width){requestAnimationFrame(step);return;} // hidden: wait
const KT=.035,KL=.12,DMP=.8;
all.forEach(n=>{n.fx=KT*(n.tx-n.x);n.fy=KT*(n.ty-n.y);});
all.forEach(n=>{if(!n.p)return;const p=n.p,ex=(n.x-p.x)-(n.tx-p.tx),ey=(n.y-p.y)-(n.ty-p.ty);n.fx-=KL*ex;n.fy-=KL*ey;p.fx+=KL*ex*.6;p.fy+=KL*ey*.6;});
all.forEach(n=>{if(drag&&drag.mv&&drag.n===n)return;n.vx=(n.vx+n.fx)*DMP;n.vy=(n.vy+n.fy)*DMP;n.x+=n.vx;n.y+=n.vy;});
all.forEach(n=>{n.el.setAttribute('transform',`translate(${n.x},${n.y})`);if(n.ln){const p=n.p;n.ln.setAttribute('x1',p.x+12+p.w+7);n.ln.setAttribute('y1',p.y);n.ln.setAttribute('x2',n.x-(n.c?7:6));n.ln.setAttribute('y2',n.y);}});
let x0=Infinity,y0=Infinity,x1=-Infinity,y1=-Infinity;all.forEach(n=>{x0=Math.min(x0,n.tx-12,n.x-12);y0=Math.min(y0,n.ty-20,n.y-20);x1=Math.max(x1,n.tx+n.w+20,n.x+n.w+20);y1=Math.max(y1,n.ty+20,n.y+20);});
const pad=30,r=svg.getBoundingClientRect(),asp=r.width/r.height;let w=x1-x0+pad*2,h=y1-y0+pad*2;if(w/h<asp)w=h*asp;else h=w/asp;const Z=1.4,cap=w<r.width/Z;if(cap){w=r.width/Z;h=r.height/Z;}const tvEl=document.querySelector(".tv"),off=tvEl?Math.max(0,tvEl.getBoundingClientRect().left-r.left):0;const tx=cap?x0+6-off*w/r.width:(x0+x1)/2-w/2,ty=cap?y0-pad:(y0+y1)/2-h/2;
if(!drag||!drag.mv){const L=.08;vb.x+=(tx-vb.x)*L;vb.y+=(ty-vb.y)*L;vb.w+=(w-vb.w)*L;vb.h+=(h-vb.h)*L;}
svg.setAttribute('viewBox',`${vb.x} ${vb.y} ${vb.w} ${vb.h}`);requestAnimationFrame(step);}
function start(){layout();all.forEach(n=>{n.x=n.tx;n.y=n.ty;});let x1=0,y1=0;all.forEach(n=>{x1=Math.max(x1,n.tx+n.w+20);y1=Math.max(y1,n.ty+20);});vb={x:-40,y:-40,w:x1+80,h:y1+80};requestAnimationFrame(step);}
Promise.all([document.fonts.load('17px Rubik'),document.fonts.load('italic 17px Rubik'),document.fonts.load('600 17px Rubik')]).catch(()=>{}).then(start);})();
