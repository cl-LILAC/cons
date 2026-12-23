// All art is drawn at 24 pixels to the tile. Positions are model indices.
const CellarArt = (() => {
  const tile = 24, W = 360, H = 216;
  const sprites = {
    mage: [
      "..........oo......",
      "........ooyyo.....",
      ".......opphoo.....",
      "......opvho.......",
      ".....opvvho.....y.",
      ".....oyyyyo....ygy",
      "...oohhvvvhoo...y.",
      "..ohppvvvhhvho.obo",
      "...ooooooohooo.obo",
      "....ocioicco...obo",
      "....ofciicfo...obo",
      "....offciffo..ofo.",
      "...ovwfffwvhooboo.",
      "..opvhwfwvhvvobo..",
      "..ohvhwfwvhhoo....",
      ".opvhbyyybhhho....",
      ".ohhvwvvvwvhho....",
      "ohhvhwvvvwhhhho...",
      "oohhwvvvvvwhhoo...",
      "..ooobooobooo....."
    ],
    troll: [
      "......................",
      ".oo................oo.",
      ".ofo....ooooo.....ofo.",
      ".owfo.oohrmrhoo..ofwo.",
      ".oowoohmrmmrmmhoowwo..",
      "..obfrmmrrrmmmmrfbo...",
      "...ohrrrrtrtrrrrho....",
      "oo.omrrrtttrrrrmmo.oo.",
      "orhohoorrtrrooohoohro.",
      ".obrocyocrrocycormbo..",
      "..ohrooomtmooorhho....",
      "...ommrbtrrbrrmmo.....",
      "..oomwcccccccwfmoo....",
      ".orroffhkkkhfforrro...",
      "omtrrobbrrrbborrtrmo..",
      "ortmrogssggsgormmtro..",
      "ormmmoggybyggommmmro..",
      ".owfobgggsgggbofwwo...",
      "..ooommhhoohhmmooo....",
      "...ofwmmhoohmmwfo.....",
      "...oooooo..oooooo....."
    ],
    witch: [
      "....yo.....oy.....",
      "...oy.o...o.yo....",
      "...of.ororo.fo....",
      "...ofortrtrofo....",
      "....oktrtrtko.....",
      "....okrtrtrko.....",
      "....okccyccko.....",
      "...okocicicoko....",
      "...orogsisgoro....",
      "...okrogggorko....",
      "..okrtowgwotrko...",
      "..orrokoyokorro...",
      ".okyokkkykkkoyko..",
      "..o.oksfyfsko.o...",
      "po.okrkfyfkrko.op.",
      ".pokrkkfyfkkrkop..",
      "..orkkfyffkkro....",
      ".orkkkfyfkkkkro...",
      ".ookkfyfkkkkkoo...",
      "...ooyooooooo....."
    ],
    rune: [
      ".....yfy.....","....yfgyy....","...yygccgy...","..yggcccgfy..",
      ".yggcyfccggy.","yggcccyfccggy","fgcccctyccccf","ygcccycbyccgy",
      ".yfcycccfygy.","..yycccccgy..","...yycccgy...","....ygggy....",".....yfy....."
    ],
    torch: ["...y..",".y.yt.",".tyfy.","tyffyt",".tyyt.","..rr..",".obbo.",".orbo.","..bo..","..oo.."]
  };
  const base = {o:"#100f20",c:"#24162b",b:"#754127",y:"#ffcf63",f:"#fff3c7",w:"#c8b19b",
    p:"#c0b5ff",h:"#534385",v:"#8f78d9",i:"#ffde87",g:"#359da7",s:"#83eed0",
    t:"#ff9d70",r:"#d8674b",m:"#943e39",k:"#501f39"};
  const palettes = {
    mage: base, troll:{...base,h:"#542837",t:"#ffc180",r:"#d88143",s:"#81ae78",g:"#356151"},
    witch:{...base,t:"#ff8094",r:"#b44168",k:"#612a54",w:"#a69aca",i:"#edff83",s:"#7afacb",g:"#3ba492"},
    rune:{...base,g:"#9e5429",t:"#fff6d6",b:"#ffe69b"},torch:base
  };
  function sprite(g,id,x,y){
    const palette=palettes[id];
    sprites[id].forEach((line,j)=>{
      for (let i=0;i<line.length;i++) {
        if (line[i]==='.') continue;
        g.fillStyle=palette[line[i]];g.fillRect(x+i,y+j,1,1);
      }
    });
  }
  function portrait(canvas,id) {
    const g=canvas.getContext('2d');
    g.clearRect(0,0,24,24);
    sprite(g,id,id==='troll'?1:3,2);
  }
  const X=p=>(p%15)*tile, Y=p=>Math.floor(p/15)*tile;
  function make(canvas) {
    const ctx=canvas.getContext('2d',{alpha:false}), ground=document.createElement('canvas');
    ground.width=canvas.width=W;ground.height=canvas.height=H;
    let g=ctx, view, cachedMap, lights=[], pools=[], cursor=-1, predicted=false, previous, at=-5000;
    const still=window.matchMedia('(prefers-reduced-motion: reduce)');
    const dot=(x,y,w,h,color)=>{g.fillStyle=color;g.fillRect(x,y,w,h);};
    function glow(x,y,r,color) {
      const a=g.createRadialGradient(x,y,0,x,y,r);
      a.addColorStop(0,color);a.addColorStop(1,color.slice(0,7)+'00');dot(x-r,y-r,r*2,r*2,a);
    }
    function border(x,y,w,col){
      for(const [l,t,dx,dy] of [[x,y,1,1],[x+w-1,y,-1,1],[x,y+w-1,1,-1],[x+w-1,y+w-1,-1,-1]]) {
        dot(l,t,dx*6,dy,col);dot(l,t,dx,dy*6,col);dot(l+dx,t+dy,dx,dy,col);
      }
    }
    function build(map){
      g=ground.getContext('2d');cachedMap=map;lights=[];pools=[];
      let seed=172;
      const rnd=n=>{seed=(Math.imul(1664525,seed)+1013904223)>>>0;return (seed>>>12)%n;};
      const off=[-15,-1,1,15],edge=(i,h,col)=>{
        if(i===0)dot(0,0,24,h,col);
        if(i===1)dot(0,0,h,24,col);
        if(i===2)dot(24-h,0,h,24,col);
        if(i===3)dot(0,24-h,24,h,col);
      };
      function brick(x,y,w,h,col,top){
        dot(x,y,w,h,col);dot(x+1,y,w-2,1,top);
        dot(x,y+1,1,h-2,"#c5c5f20f");dot(x,y+h-1,w,1,"#090c195c");
        for(let i=0;i<4;i++)dot(x+1+rnd(w-3),y+1+rnd(h-2),1+rnd(2),1,rnd(2)?"#08061b32":"#d9eaff11");
      }
      function floor(){
        const stone=["#333544","#343746","#393947","#353645","#383949"][rnd(5)];
        dot(0,0,24,24,"#212535");dot(0,1,23,22,stone);dot(1,0,21,1,stone);
        dot(1,0,20,1,"#e9e5ff11");dot(0,1,1,21,"#f6d6ff08");dot(0,22,23,1,"#13162a40");
        for(let i=0;i<12;i++)dot(1+rnd(20),1+rnd(21),rnd(3)+1,1,rnd(2)?"#77728d25":"#17182e3b");
        if(!rnd(6)){
          let x=rnd(16)+4;
          for(let i=0;i<7;i++){x+=rnd(3)-1;dot(x,i,1,2,"#191b287e");dot(x+1,i,1,1,"#cbcbea15");}
        }
      }
      function water(p){
        pools.push(p);dot(0,0,24,24,"#16435a");
        for(let i=0;i<19;i++)dot(rnd(17),rnd(23),rnd(6)+2,1+rnd(2),["#206477","#183951","#216379","#4c94a02c"][rnd(4)]);
        off.forEach((d,i)=>{if(map[p+d]!=='~'){
          edge(i,4,"#207887");edge(i,2,"#399c9a");edge(i,1,"#77c6ad");
          for(let j=0;j<4;j++) {
            const u=rnd(20);
            if(i===0||i===3)dot(u,i===0?2:20,2+rnd(3),1,"#63b6ab");
            else dot(i===1?2:20,u,1,2+rnd(3),"#63b6ab");
          }
        }});
      }
      function copper(p){
        dot(1,1,21,21,"#663731");dot(2,2,19,19,"#9b5d3c");dot(3,3,17,17,"#402833");
        for(const x of [2,19])for(const y of [2,19])dot(x,y,2,2,"#eca860");
        for(const d of off)if("=~".includes(map[p+d])){
          const x=d===-1?0:8,y=d===-15?0:8,wide=Math.abs(d)===1;
          dot(x,y,wide?16:7,wide?7:16,"#a66543");dot(x+1,y+1,wide?15:5,wide?5:15,"#e09855");
          dot(x+2,y+2,wide?14:3,wide?3:14,"#713829");
        }
        dot(8,8,7,7,"#dc8b4c");dot(9,9,5,5,"#f0b165");dot(10,10,3,3,"#814739");
      }
      function wall(p){
        const shade=()=>["#40465f","#44475d","#484961","#393e56"][rnd(4)];
        dot(0,0,24,24,"#171829");
        for(let row=0;row<3;row++){
          const y=row*6, split=rnd(6)+6+(row%2)*5;
          brick(0,y,split-1,5,shade(),"#575a70");brick(split,y,24-split-1,5,shade(),"#555971");
        }
        brick(0,18,23,5,"#292940","#3b415b");
        if(map[p+15]!=='#'){
          dot(0,10,24,14,"#10132166");dot(0,17,24,7,"#0a0d1a60");
          dot(0,8,24,2,"#15162a");brick(0,1,23,7,"#545571","#757593");
          dot(0,21,23,2,"#37384b");
          if(rnd(3)===0){
            dot(5,9,14,13,"#141529");dot(6,9,12,12,"#222239");
            for(const x of [6,10,14,17])dot(x,10,1,11,"#48405a");
          }
          if((p<15 && [2,6,11].includes(p))||[48,78,94,100,84,34,26].includes(p))lights.push(p);
        }
        if(!(p%15)||p%15===14||p>=120)dot(0,0,24,24,"#0a0b1c48");
      }
      function stairs(){
        dot(2,1,20,21,"#100f1d");dot(3,1,2,20,"#9c6940");dot(19,1,2,20,"#9c6940");
        for(let i=0;i<5;i++){
          dot(5+i,18-i*3,14-2*i,2,"#8f5932");dot(5+i,17-i*3,14-2*i,1,"#eeb975");
        }
        dot(11,1,2,6,"#fff1ad");dot(10,2,4,1,"#fff1ad");dot(9,3,6,1,"#fff1ad");
      }
      for(let p=0;p<map.length;p++){
        g.save();g.translate(X(p),Y(p));const ch=map[p];
        if(ch==='#')wall(p);
        else {
          if(ch==='~')water(p);else floor();
          if(ch==='=')copper(p);if(ch==='>')stairs();
          if(map[p-15]==='#'){
            for(let y=0;y<8;y++)dot(0,y,24,1,'rgba(8,6,23,'+(8-y)*.069+')');
          }
          if(map[p-1]==='#') {edge(1,3,"#080c1d33");edge(1,1,"#10122247");}
          if(ch==='.'&&off.some(d=>map[p+d]==='~')&&rnd(3)===0){
            for(let j=0;j<5;j++){const x=3+rnd(6);dot(x,18-rnd(5),1,5,"#488175");dot(x-1,18-rnd(3),1,1,"#7a9275");}
          }
        }
        g.restore();
      }
      for(let p=0;p<map.length;p++)if(map[p]==='#'&&map[p+15]!=='#'&&rnd(3)===0){
        const l=X(p)+4+rnd(12);
        for(let i=0;i<4;i++){
          const len=rnd(15)+4,x=l+i*2;
          dot(x,Y(p)+1,1,len,"#214445");
          for(let j=1;j<len;j+=2)dot(x-rnd(2),Y(p)+j,2,2,rnd(3)?"#316158":"#598366");
        }
      }
      const vignette=g.createRadialGradient(180,108,55,180,108,208);
      vignette.addColorStop(0,"#0f0b2000");vignette.addColorStop(.75,"#08071c29");vignette.addColorStop(1,"#060619b8");
      dot(0,0,W,H,vignette);
      for(const p of lights) glow(X(p)+12,Y(p)+16,41,"#f3892b44");
      g=ctx;
    }
    function draw(now) {
      if(!view)return;
      const t=still.matches?0:now/1000;
      const w=view,age=now-at;
      if(cachedMap!==w.map)build(w.map);
      g.drawImage(ground,0,0);
      for(const p of pools){
        for(let i=0;i<4;i++){
          const phase=t*1.8+p*71+i*3.3, x=X(p)+4+(p*89+i*3)%12+Math.round(Math.sin(phase)*2);
          const y=Y(p)+4+(p*73+i*17)%16;
          dot(x,y,3+i%3,1,Math.cos(phase)>.65?"#86dfdb9c":"#4c9daf6b");
          dot(x-2,y+1,2,1,"#58a9bc99");
        }
      }
      for(const p of lights){
        const a=Math.sin(14*t+p),x=X(p)+12,y=Y(p)+14;
        glow(x,y,19+2*a,"#ff9f4377");sprite(g,"torch",x-3,y-4+Math.round(a*.65));
        dot(x+2,y-8+Math.round(a*2),1,1,"#f6bc59");
      }
      const door=w.map.indexOf('>');glow(X(door)+12,Y(door)+10,20,w.rune===null?"#ffdb7585":"#ffb93a38");
      if(w.rune!==null){
        const x=X(w.rune),y=Y(w.rune),bob=Math.round(Math.sin(t*3));
        glow(x+12,y+11,22+2*bob,"#ffbf2799");
        sprite(g,"rune",x+6,y+5+bob);dot(x+4,y+12+bob,1,1,"#fff4b2");dot(x+19,y+7-bob,1,1,"#f8db8e");
      }
      if(predicted || (!still.matches && age<680)) {
        const amount=predicted?.65:1-age/680;
        g.globalAlpha=amount;
        for(const [,kind,path] of w.events){
          if(kind==='spark')for(const p of path){
            dot(X(p),Y(p),24,24,"#94d7fd51");
            const y=Y(p)+12;let h=0;
            for(let j=0;j<24;j++){const h2=Math.round(Math.sin(j*1.5+p+Math.floor(t*20))*2);dot(X(p)+j,y+Math.min(h,h2),1,Math.abs(h-h2)+1,"#d7faff");h=h2;}
          }
          if(kind==='push'||kind==='blink')for(const p of path)border(X(p)+2,Y(p)+2,20,"#e9cc86");
        }
        g.globalAlpha=1;
      }
      if(cursor>=0&&w.map[cursor]!=='#')dot(X(cursor),Y(cursor),24,24,"#fff8de19");
      for(const [i,id] of ['mage','troll','witch'].entries()){
        const m=w[id];if(!m.hp)continue;
        const p=m.pos, before=previous?.[id]?.pos??p;
        const back=still.matches?0:Math.max(0,1-age/135)**2;
        const x=Math.round(X(p)+(X(before)-X(p))*back),y=Math.round(Y(p)+(Y(before)-Y(p))*back);
        const bob=Math.round(Math.sin(t*2.5+i*2));
        if(id==='mage')glow(x+11,y+12,22,"#a68dfc66");
        if(id==='witch'&&w.chant)glow(x+11,y+11,29,"#ff427e8c");
        if(m.coat==='wet'){dot(x+1,y+19,22,2,"#78c0d2");dot(x+4,y+21,16,1,"#9deee8");}
        dot(x+4,y+18,16,4,"#080816a3");dot(x+2,y+19,20,2,"#090b189f");
        sprite(g,id,x+(id==='troll'?1:3),y+(id==='witch'?bob:1));
        if(id==='mage'){dot(x+9,y-6+bob,7,1,"#feecaf");dot(x+10,y-5+bob,5,1,"#feecaf");dot(x+11,y-4+bob,3,1,"#feecaf");dot(x+12,y-3+bob,1,1,"#feecaf");}
        if(id!=='mage'&&id===w.aim)border(x,y,24,bob>0?"#fff1b5":"#efb765");
        if(id!=='mage'){
          dot(x+3,y+22,18,2,"#150d18");dot(x+4,y+22,Math.round(m.hp/(id==='troll'?5:6)*16),1,"#ff836a");
        }
        if(id==='witch'&&w.chant){
          dot(x+11,y-6+bob,2,4,"#ff90aa");dot(x+11,y-1+bob,2,1,"#fff4d5");
        }
        if(w.rune===p) {dot(x-1,y-1,5,5,"#a9652b");dot(x,y,3,3,"#ffde6b");}
      }
      if(previous && !still.matches && age<815){
        g.font='bold 10px monospace';g.textAlign='center';
        for(const id of ['mage','troll','witch']){
          const delta=previous[id].hp-w[id].hp;if(!delta) continue;
          const p=w[id].pos, x=X(p)+12,y=Y(p)+6-Math.round(age/75);
          g.fillStyle='#170d1e';g.fillText('−'+delta,x+1,y+1);
          g.fillStyle='#ffb19a';g.fillText('−'+delta,x,y);
        }
      }
    }
    let timer;
    function tick(){
      if(document.hidden||still.matches)return;
      draw(performance.now());timer=setTimeout(tick,performance.now()-at<200?30:120);
    }
    function restart(){clearTimeout(timer);draw(performance.now());tick();}
    document.addEventListener('visibilitychange',restart);still.addEventListener?.('change',restart);
    return {
      render(w,preview,animate){
        previous=animate?view:null;view=w;predicted=preview;at=animate?performance.now():-5000;
        restart();
      },
      hover(p){cursor=p;draw(performance.now());},
      locate(e){
        const box=canvas.getBoundingClientRect();
        const x=Math.floor((e.clientX-box.left)*15/box.width),y=Math.floor((e.clientY-box.top)*9/box.height);
        return x>=0&&x<15&&y>=0&&y<9?y*15+x:-1;
      }
    };
  }
  return {make,portrait};
})();
