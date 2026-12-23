const CellarArt = (() => {
  'use strict';
  const colours=['#757b8d','#7988a8','#6be8fa','#ffa75c','#c4d8ff','#ffd252','#fff9d7','#b2f585','#ff95dc'];
  const load=url=>{const image=new Image();image.src=url;return image;};
  const atlas=load(CellarStudy.glyphs);
  const ready=atlas.decode();
  const surface=(width,height)=>{
    const canvas=document.createElement('canvas');
    canvas.width=width;canvas.height=height;return canvas;
  };
  // Tint the same nine coverage masks for the status strip and the 2D view.
  let sheet;
  function tinted() {
    if(sheet)return sheet;
    const c=surface(288,288),ctx=c.getContext('2d');
    ctx.drawImage(atlas,0,0);
    const image=ctx.getImageData(0,0,288,288),d=image.data;
    for(let i=0;i<9;i++){
      const colour=parseInt(colours[i].slice(1),16);
      const rgb=[colour>>16,colour>>8&255,colour&255];
      for(let y=0;y<96;y++)for(let x=0;x<96;x++) {
        const j=4*((Math.floor(i/3)*96+y)*288+(i%3)*96+x);
        const a=d[j]/255;
        const alpha=Math.max(d[j],i>=2?d[j+1]*0.86:0);
        for(let k=0;k<3;k++)d[j+k]=alpha?rgb[k]*(a*255/alpha):0;
        d[j+3]=alpha;
      }
    }
    ctx.putImageData(image,0,0);sheet=c;return c;
  }
  function letter(ctx,id,x,y,size) {
    ctx.drawImage(tinted(),id%3*96,Math.floor(id/3)*96,96,96,x,y,size,size);
  }
  function portrait(canvas,id){
    canvas.width=canvas.height=96;
    ready.then(()=>letter(canvas.getContext('2d'),id==='witch'?8:7,0,0,96));
  }

  // No WebGL? Use the empty rooms rendered by the native graph. State,
  // traces and letters are still live. This view redraws only on input.
  async function still(canvas){
    const plates=CellarStudy.floor.map(load);
    await Promise.all(plates.map(p=>p.decode()));
    const ctx=canvas.getContext('2d');
    function stroke(colour,width,...points) {
      ctx.strokeStyle=colour;ctx.lineWidth=width;ctx.beginPath();
      for(const [x,y] of points)ctx.lineTo(x,y);
      ctx.stroke();
    }
    function mark(layer,i,colour) {
      const j=i+layer;
      const edges=data[j],wave=data[j+1],hit=data[j+2],push=data[j+3];
      if(!wave&&!hit&&!push)return;
      ctx.fillStyle=colour+'40';ctx.fillRect(-32,-32,64,64);
      ctx.save();
      for(let k=0;k<4;k++){
        ctx.save();
        ctx.rotate([Math.PI,0,-Math.PI/2,Math.PI/2][k]);
        if(edges&(1<<k))stroke(colour,2.2,[0,0],[9,5],[17,-3],[21,3],[32,0]);
        if(push===k+1){
          stroke(colour,2.7,[-18,0],[22,0]);
          stroke(colour,2.7,[11,-12],[23,0],[11,12]);
        }
        ctx.restore();
      }
      if(wave===1||push>4){
        ctx.strokeStyle=colour;ctx.lineWidth=1.8;ctx.beginPath();ctx.arc(0,0,24,0,2*Math.PI);ctx.stroke();
      }
      if(hit)stroke(colour,2.5,[0,29],[29,0],[0,-29],[-29,0],[0,29]);
      ctx.restore();
    }
    let data;
    return frame=>{
      data=frame.data;
      if(frame.strength)ctx.drawImage(plates[frame.room],0,0);
      else{ctx.fillStyle='#090c14';ctx.fillRect(0,0,960,576);}
      for(let p=0;p<135;p++){
        const i=4*p,id=data[i+1],flags=data[i+2];
        ctx.save();ctx.translate(32+64*(p%15),32+64*Math.floor(p/15));
        if(frame.strength&&id>=5) {
          const glow=ctx.createRadialGradient(0,0,3,0,0,56);
          glow.addColorStop(0,colours[id]+'5e');glow.addColorStop(1,colours[id]+'00');
          ctx.fillStyle=glow;ctx.fillRect(-56,-56,112,112);
        }
        if(frame.power){mark(540,i,'#75ecff');mark(1080,i,'#ff88db');}
        if(flags&4)stroke('#ffd459',2,[-29,0],[0,-29],[29,0],[0,29],[-29,0]);
        if(flags&1)for(let k=0;k<4;k++){
          stroke('#ffda81',3,[17,29],[29,29],[29,17]);ctx.rotate(Math.PI/2);
        }
        if(flags&2)stroke('#72fcff',2.5,[-11,25],[11,25]);
        if(flags&8)stroke('#ff99cc',3,[-9,-26],[9,-26]);
        if(p===frame.hover){ctx.strokeStyle='#e0f1ffbb';ctx.lineWidth=1.5;ctx.strokeRect(-29,-29,58,58);}
        letter(ctx,id,-32,-32,64);
        ctx.restore();
      }
    };
  }
  function make(holder){
    const reduced=matchMedia('(prefers-reduced-motion:reduce)');
    let mode=reduced.matches?'still':'live',visible=true,paint,live=false;
    let view,preview=false,focus=0,start=-Infinity,origin=0,request=0,last=-Infinity;
    const frame={time:2.5,power:0,phase:5,hover:-1,strength:1};
    const buttons=[...document.querySelectorAll('[data-mode]')];
    function update(now=performance.now(),force=false){
      if(!view||!paint||document.hidden||!visible)return;
      const animate=live&&mode==='live';
      if(animate&&!request)request=requestAnimationFrame(t=>{request=0;update(t);});
      if(!force&&animate&&now-last<1000/30-1)return;
      last=now;
      frame.time=animate?(now/1000)%4096:2.5;
      const elapsed=Math.max(0,now-start);
      frame.phase=animate?(preview||focus?((now-origin)%2400)/150:elapsed/65):5;
      frame.power=preview||focus?1:animate?Math.min(1,Math.max(0,(1250-elapsed)/480)):0;
      frame.strength=mode==='plain'?0:1;
      paint(frame);
    }
    function redraw(){update(performance.now(),true);}
    function select(value) {
      mode=value;
      holder.dataset.mode=mode;
      for(const b of buttons)b.setAttribute('aria-pressed',String(b.dataset.mode===mode));
      if(mode!=='live'&&request){cancelAnimationFrame(request);request=0;}
      redraw();
    }
    function stage(v,id){
      if(view===v&&id===focus)return;
      view=v;focus=id;origin=performance.now();
      const [packet,mage,witch,rune,lead]=v.scene(id);
      Object.assign(frame,{data:new Uint8Array(packet),room:v.room,mage,witch,rune,lead});
    }
    function show(canvas,renderer,backend){
      holder.replaceChildren(canvas);paint=renderer;live=backend==='webgl2';
      holder.dataset.backend=backend;
      document.getElementById('medium').textContent=live?'GLisp  /  WebGL 2':'GLisp  /  Still plates';
      buttons[0].hidden=!live;
      select(!live&&mode==='live'?'still':mode);
    }
    async function fallback(){
      const canvas=surface(960,576);
      show(canvas,await still(canvas),'canvas');
    }
    async function startRenderer(){
      await ready;
      const canvas=surface(960,576);
      try{
        const renderer=cellarGL(canvas,atlas);
        if(renderer){
          canvas.addEventListener('webglcontextlost',()=>{if(canvas.parentNode===holder)fallback();});
          show(canvas,renderer,'webgl2');return;
        }
      }catch(e){console.warn('Using the native GLisp plates',e);}
      await fallback();
    }
    buttons.forEach(b=>b.onclick=()=>select(b.dataset.mode));
    select(mode);
    reduced.addEventListener('change',e=>{if(e.matches)select('still');});
    document.addEventListener('visibilitychange',redraw);
    new IntersectionObserver(([entry])=>{visible=entry.isIntersecting;if(visible)redraw();}).observe(holder);
    startRenderer();
    return {
      render(v,peek,animate){
        preview=peek;
        if(animate)start=performance.now();
        else if(v!==view||peek)start=-Infinity;
        stage(v,0);redraw();
      },
      inspect(id){stage(view,id);redraw();},
      hover(cell){frame.hover=cell;redraw();},
      cycle(){
        const list=buttons.filter(b=>!b.hidden).map(b=>b.dataset.mode);
        select(list[(list.indexOf(mode)+1)%list.length]);
      },
      locate(e){
        const box=holder.getBoundingClientRect();
        const x=Math.floor((e.clientX-box.left)*15/box.width),y=Math.floor((e.clientY-box.top)*9/box.height);
        return x>=0&&x<15&&y>=0&&y<9?y*15+x:-1;
      }
    };
  }
  return {make,portrait};
})();
