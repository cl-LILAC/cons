const CellarArt = (() => {
  'use strict';
  const colours={'.':'#6a7e96','#':'#7a8ca8','~':'#68cbeb','=':'#ff9248','>':'#b7d4ff',
                 '*':'#ffcf43','@':'#fffddf','T':'#a5ef6e','W':'#ff7dc2'};
  const load=url=>{const image=new Image();image.src=url;return image;};
  const atlas=load(CellarStudy.glyphs);
  const ready=atlas.decode();
  const surface=(width,height)=>{
    const canvas=document.createElement('canvas');
    canvas.width=width;canvas.height=height;return canvas;
  };
  // Same strikes as the shader. Use the red channel as coverage, including
  // on the enemy buttons. The green halo is optional in the software view.
  let sheet;
  function tinted() {
    if(sheet)return sheet;
    const {width,height}=atlas;
    const c=surface(width,height),ctx=c.getContext('2d');
    ctx.drawImage(atlas,0,0);
    const image=ctx.getImageData(0,0,width,height),d=image.data;
    for(const [char,ink] of Object.entries(colours)){
      const code=char.charCodeAt(0),colour=parseInt(ink.slice(1),16);
      for(let y=0;y<16;y++)for(let x=0;x<12;x++){
        const j=4*((Math.floor(code/16)*16+y)*width+(code%16)*12+x);
        d[j+3]=d[j];d[j]=colour>>16;d[j+1]=colour>>8&255;d[j+2]=colour&255;
      }
    }
    ctx.putImageData(image,0,0);sheet=c;return c;
  }
  function letter(ctx,code,x,y){
    ctx.imageSmoothingEnabled=false;
    ctx.drawImage(tinted(),code%16*12,Math.floor(code/16)*16,12,16,x,y,36,48);
  }
  function portrait(canvas,id){
    canvas.width=36;canvas.height=48;
    ready.then(()=>letter(canvas.getContext('2d'),(id==='witch'?'W':'T').charCodeAt(0),0,0));
  }

  // Keep the static torchlit letters from the native graph. Replace just
  // the cells occupied by the player, creatures and rune with bare floor.
  async function still(canvas){
    const ink=CellarStudy.ink.map(load),bare=CellarStudy.bare.map(load);
    await Promise.all([...ink,...bare].map(p=>p.decode()));
    const ctx=canvas.getContext('2d');
    function stroke(colour,width,...points) {
      ctx.strokeStyle=colour;ctx.lineWidth=width;ctx.beginPath();
      for(const [x,y] of points)ctx.lineTo(x,y);
      ctx.stroke();
    }
    function light(x,y,r,colour) {
      const glow=ctx.createRadialGradient(x,y,1,x,y,r);
      glow.addColorStop(0,colour+'68');glow.addColorStop(.5,colour+'20');glow.addColorStop(1,colour+'00');
      ctx.fillStyle=glow;ctx.fillRect(x-r,y-r,2*r,2*r);
    }
    function mark(data,j,colour) {
      const edges=data[j],wave=data[j+1],hit=data[j+2],push=data[j+3];
      if(!wave&&!hit&&!push)return;
      light(0,0,23,colour);
      for(let k=0;k<4;k++){
        ctx.save();
        ctx.rotate([Math.PI,0,-Math.PI/2,Math.PI/2][k]);
        if(edges&(1<<k))stroke(colour,1.6,[0,0],[6,3],[10,-3],[14,2],[k<2?20:24,0]);
        if(push===k+1){
          stroke(colour,2,[-13,0],[14,0]);
          stroke(colour,2,[6,-8],[14,0],[6,8]);
        }
        ctx.restore();
      }
      if(wave===1||push>4){
        ctx.strokeStyle=colour;ctx.lineWidth=1.5;ctx.beginPath();ctx.ellipse(0,0,15,18,0,0,2*Math.PI);ctx.stroke();
      }
      if(hit)stroke(colour,1.8,[0,23],[19,0],[0,-23],[-19,0],[0,23]);
    }
    const x=p=>40*(5+p%15),y=p=>48*(2+Math.floor(p/15));
    return frame=>{
      const {data,mage,witch,rune}=frame;
      if(frame.strength){
        ctx.drawImage(ink[frame.room],0,0);
        for(let p=0;p<135;p++){
          if(data[4*p]===data[4*p+1])continue;
          const left=x(p)-20,top=y(p)-24;
          ctx.drawImage(bare[frame.room],left,top,40,48,left,top,40,48);
        }
        ctx.globalCompositeOperation='lighter';
        if(mage>=0)light(x(mage),y(mage),118,'#af823e');
        if(witch>=0)light(x(witch),y(witch),110,'#cb2575');
        if(rune>=0)light(x(rune),y(rune),62,'#ec9e1b');
        ctx.globalCompositeOperation='source-over';
      }else{ctx.fillStyle='#05070d';ctx.fillRect(0,0,960,576);}
      for(let p=0;p<135;p++){
        const i=4*p,code=data[i+1],flags=data[i+2],c=String.fromCharCode(code);
        ctx.save();ctx.translate(x(p),y(p));
        if(frame.power){
          mark(data,540+i,'#75ecff');mark(data,1080+i,'#ff88db');
          if('@TW*'.includes(c))light(0,0,20,'#04080d');
        }
        if(!frame.strength||code!==data[i]){
          if(frame.strength){ctx.shadowColor=colours[c];ctx.shadowBlur=6;}
          letter(ctx,code,-18,-24);
          ctx.shadowBlur=0;
        }
        if(flags&1){
          for(const side of [-1,1])
            stroke('#ffc353',2.5,[10*side,-22],[19*side,-22],[19*side,22],[10*side,22]);
        }
        if(flags&2)stroke('#3becff',3,[-10,22],[10,22]);
        if(flags&8)for(const side of [-1,1])stroke('#ff86d3',3,[side*3,-22],[side*7,-22]);
        if(flags&4&&c!=='*'){
          stroke('#ffcf43',3,[8,-17],[16,-17]);stroke('#ffcf43',3,[12,-21],[12,-13]);
        }
        if(p===frame.hover){
          ctx.fillStyle='#beecff32';ctx.fillRect(-20,-24,40,48);
          for(const side of [-1,1])stroke('#cce3ff',3,[10*side,22],[20*side,22]);
        }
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
        const box=holder.firstElementChild?.getBoundingClientRect();
        if(!box)return -1;
        const x=Math.floor((e.clientX-box.left)*24/box.width-4.5),y=Math.floor((e.clientY-box.top)*12/box.height-1.5);
        return x>=0&&x<15&&y>=0&&y<9?y*15+x:-1;
      }
    };
  }
  return {make,portrait};
})();
