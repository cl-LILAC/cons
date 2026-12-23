(() => {
  'use strict';
  const $=id=>document.getElementById(id);
  const game=createCellar(window.jscl), art=CellarArt.make($('board'));
  const enemyIds=['troll','witch'], choices=game.spells(false);
  let state,w,plan,preview=false,held=false,history=[],selected=2,volume=false,ctx;
  let lastTurn='';
  const print=t=>typeof t==='string'?t:'('+t.map(print).join(' ')+')';
  function pretty(t){
    if(!Array.isArray(t))return t;
    if(t[0]==='do')return '(do '+t.slice(1).map(print).join('\n    ')+')';
    if(t[0]==='if')return '(if '+print(t[1])+'\n    '+print(t[2])+'\n    '+print(t[3])+')';
    if(t[0]==='let')return '(let '+print(t[1])+'\n  '+pretty(t[2]).replaceAll('\n','\n  ')+')';
    return print(t);
  }
  function playTone(kind){
    if(!volume||!ctx)return;
    const notes={walk:[165],hit:[130,98],spark:[392,784,987],push:[293,185],gold:[523,658,784],
      blink:[392,523,1046],witch:[277,220],won:[392,494,587,784,988],lost:[294,247,175,147]};
    const tones=notes[kind]||[440];
    for(let i=0;i<tones.length;i++){
      const osc=ctx.createOscillator(),env=ctx.createGain(),t=ctx.currentTime+i*.068;
      osc.type=kind==='walk'?'sine':'triangle';osc.frequency.value=tones[i];
      env.gain.setValueAtTime(.001,t);env.gain.exponentialRampToValueAtTime(.065,t+.008);
      env.gain.exponentialRampToValueAtTime(.0001,t+.22);
      osc.connect(env).connect(ctx.destination);osc.start(t);osc.stop(t+.25);
    }
  }
  $('soundBtn').onclick=()=>{
    if(!window.AudioContext){$('soundBtn').hidden=true;return;}
    ctx ||= new AudioContext();ctx.resume();volume=!volume;
    $('soundBtn').setAttribute('aria-pressed',String(volume));
    $('soundBtn').querySelector('use').setAttribute('href',volume?'#sound':'#mute');playTone('gold');
  };
  function setInk(){
    const output=$('ink'),source=$('source');
    output.replaceChildren();
    const path=[],counts=[];
    for(const word of source.value.split(/([a-z-]+\??|[()])/ig)){
      if(!word)continue;
      const span=document.createElement('span');span.textContent=word;
      span.className=/^(?:do|if|let|twice|wet\?|linked\?)$/i.test(word)?'s':/^(?:push|spark|blink|at)$/i.test(word)?'v':
        /^[()]$/.test(word)?'paren':/^(?:target|self)$/i.test(word)?'a':'';
      if(word==='('){
        if(counts.length)path.push(counts[counts.length-1]++);
        counts.push(0);
      }else if(word!==')'&&word.trim()&&counts.length)counts[counts.length-1]++;
      span.dataset.path=path.join('.');
      if(word===')'){counts.pop();path.pop();}
      output.append(span);
    }
    output.append('\n');syncScroll();
  }
  function syncScroll(){
    $('ink').scrollTop=$('source').scrollTop;$('ink').scrollLeft=$('source').scrollLeft;
  }
  function write(tree){
    $('source').value=pretty(tree);$('source').scrollTop=0;
    setInk();
  }
  function choose(i){
    selected=i;
    const source=choices[i][1];write(game.plan(source).tree);
    cancelPreview();render();
  }
  const quickNames=['Push','Spark','Undertow','Backwash','Weather eye','Blink'];
  choices.forEach(([name,source],i)=>{
    const button=document.createElement('button'),num=document.createElement('span');
    num.textContent=i+1;button.append(num,quickNames[i]);button.title=name+' · '+source;
    button.onclick=()=>choose(i);$('quick').append(button);
  });
  function edit(mode){
    if(!plan.tree)return;
    let t=plan.tree;
    if(mode==='reverse'){
      if(t[0]!=='do')return;
      t=t.slice(0,-2).concat([t.at(-1),t.at(-2)]);
    }else if(mode==='repeat')t=['twice',t];
    else t=[...(t[0]==='do'?t:['do',t]),[mode,'target']];
    if(pretty(t).length>640)return;
    write(t);cancelPreview();render();
  }
  function cancelPreview(){preview=false;held=false;}
  function meter(id,n,max){
    const e=$(id);e.replaceChildren();
    for(let i=0;i<max;i++){const piece=document.createElement('i');if(i<n)piece.className='full';e.append(piece);}
    e.setAttribute('aria-label',n+' of '+max);
  }
  function describe(v){
    const lines=v.events.map(e=>e[3]);
    if(lines.length<=3)return lines.join(' ');
    const hits=v.events.filter(e=>['hit','gold','blink','fall'].includes(e[1])||e[3].includes('changes your'));
    const short=hits.length?hits.map(e=>e[3]).join(' '):lines.slice(-3).join(' ');
    return short.length>155?short.slice(0,151).trimEnd()+'…':short;
  }
  // Form paths count list elements, including the operator at index 0.
  // Repeated invocations can share a path, so selection uses the event id.
  let trace=null;
  function showTrace(id){
    if(!trace||trace.id===id)return;
    const {view,list,report,title}=trace;
    const cause=list.find(c=>c[0]===id);
    trace.id=id;art.inspect(id);
    $('all').setAttribute('aria-pressed',String(id===0));
    for(const b of $('forms').children)b.setAttribute('aria-pressed',String(Number(b.dataset.id)===id));
    for(const span of $('ink').querySelectorAll('.traced'))span.classList.remove('traced');
    $('report').textContent=report;$('logTitle').textContent=title;
    if(!cause)return;
    const [,caster,path,form]=cause,events=view.events.filter(e=>e[4]?.[0]===id);
    const heading=document.createElement('b');
    heading.className=caster;heading.textContent=(caster==='mage'?'You':'Witch')+' · '+print(form);
    $('logTitle').textContent='Beat '+(events[0][0]+1);
    $('report').replaceChildren(heading,'  '+events.map(e=>e[3]).join(' '));
    if(caster==='mage'&&(preview||lastTurn===$('source').value)){
      const prefix=(path||[]).join('.');
      for(const span of $('ink').children){
        const here=span.dataset.path;
        if(!prefix||here===prefix||here.startsWith(prefix+'.'))span.classList.add('traced');
      }
    }
  }
  function pin(id){
    if(!trace)return;
    trace.pin=id;showTrace(id);
  }
  function stepTrace(delta){
    if(!trace)return;
    const ids=[0,...trace.list.map(c=>c[0])];
    pin(ids[(ids.indexOf(trace.id)+ids.length+delta)%ids.length]);
  }
  function causeAt(p){
    if(!trace)return 0;
    const hits=trace.view.events.filter(e=>e[4]&&e[2]?.includes(p));
    return (hits.find(e=>e[1]==='hit')||hits.at(-1))?.[4][0]||0;
  }
  function traces(view){
    const list=view.causes,forms=$('forms');
    forms.replaceChildren();
    $('traces').hidden=!list.length||w.result!=='playing';
    trace={list,view,id:0,pin:0,report:$('report').textContent,title:$('logTitle').textContent};
    $('all').setAttribute('aria-pressed','true');
    for(const span of $('ink').querySelectorAll('.traced'))span.classList.remove('traced');
    for(const [id,caster,,form] of list){
      const b=document.createElement('button'),speaker=document.createElement('b'),arg=document.createElement('span');
      speaker.textContent=caster==='mage'?'@':'W';
      b.className=caster;b.dataset.id=id;
      arg.className='arg';arg.textContent=' '+print(form[1]);
      const word=document.createElement('span');
      word.append('('+form[0],arg,')');
      b.append(speaker,word);
      b.title=(caster==='mage'?'You':'Witch')+' · '+print(form);
      b.setAttribute('aria-label',b.title);
      b.setAttribute('aria-pressed','false');
      b.onpointerenter=e=>{if(e.pointerType==='mouse')showTrace(id);};
      b.onpointerleave=()=>showTrace(trace.pin);
      b.onclick=()=>pin(trace.pin===id?0:id);
      forms.append(b);
    }
  }
  $('all').onclick=()=>pin(0);
  function start(i){
    state=game.start(i);w=game.view(state);history=[];lastTurn='';cancelPreview();
    $('floor').selectedIndex=i;$('numeral').textContent=['I','II','III'][i];
    document.title='CONS · '+w.name;
    choose(2);
  }
  function showField(){
    const box=$('field').getBoundingClientRect();
    if(box.top < 0 || box.bottom>innerHeight)$('field').scrollIntoView({block:'start'});
  }
  function take(action){
    if(w.result!=='playing')return;
    cancelPreview();
    const next=game.apply(state,action),after=game.view(next);
    if(after.error){render();$('report').textContent=after.error;$('logTitle').textContent='No time passed';return;}
    state=next;
    if(action!=='t'){
      const word={a:'West',w:'North',s:'South',d:'East','.':'Wait',g:'Walk to the objective',r:'Rewrite',b:'Burn the scroll',l:'Study twice'};
      lastTurn=word[action]||action;
      history.unshift({start:w.time+1,end:after.time,cmd:lastTurn,events:after.events});
      if(history.length>80)history.pop();
      playTone(after.result!=='playing'?after.result:['gold','blink','spark','hit','push','witch','walk'].find(k=>after.events.some(e=>e[1]===k)));
    }
    w=after;render(action!=='t');
    if(action!=='t')showField();
  }
  function canCast(){
    return !plan.error&&w.aim!=='mage'&&w.result==='playing'&&w.mana>=plan.mana;
  }
  function cast(){
    if(canCast())take($('source').value);
  }
  function setPreview(on){
    preview=on&&canCast();render();if(preview)showField();
  }
  function render(animate=false){
    plan=game.plan($('source').value,w.learned);
    const done=w.result!=='playing',cleared=w.aim==='mage';
    if(!canCast())cancelPreview();
    const v=preview?game.view(game.apply(state,$('source').value)):w;
    const chant=w.heard&&!done;
    $('field').classList.toggle('preview',preview);$('vision').hidden=!preview;
    $('preview').setAttribute('aria-pressed',String(preview));$('previewLabel').textContent=preview?'Return':'Preview';
    $('board').setAttribute('aria-label',[v.goal,'Mage '+v.mage.cell,...enemyIds.filter(id=>v[id].hp).map(id=>id+' '+v[id].cell)].join('. '));
    art.render(v,preview,animate);
    meter('mana',v.mana,8);meter('health',v.mage.hp,10);
    $('hp').textContent=v.mage.hp;$('mp').textContent=v.mana;
    $('time').textContent=String(v.time).padStart(2,'0');
    $('go').hidden=!cleared||done||preview;
    $('goal').textContent=v.goal;$('coat').textContent=v.mage.cell+' · '+v.mage.coat;
    for(const id of enemyIds){
      const btn=$(id),m=v[id];
      btn.setAttribute('aria-pressed',String(id===w.aim));
      btn.disabled=done||!w[id].hp;
      btn.querySelector('i').textContent=m.hp+' hp';
      btn.querySelector('small').textContent=m.hp?m.cell+' · '+m.coat:'Fallen';
    }
    $('threat').classList.toggle('alert',!!chant);$('rewrite').hidden=!chant;
    const warning=$('warning');
    if(chant&&!preview){
      const formula=document.createElement('code');formula.textContent=w.heard;
      warning.replaceChildren('Witch casts this beat',formula);
      $('rewrite').title='Make the witch target herself instead';
    } else{
      const threat=[];
      if(v.troll.hp)threat.push('Troll '+v.trollIntent.toLowerCase());
      if(v.witch.hp)threat.push('Witch '+v.intent.toLowerCase());
      warning.textContent=done?'The run has ended.':threat.length?threat.join('  ·  '):'The room is quiet. The way is clear.';
    }
    if(hoverTarget!==-1&&!preview)noteHover(hoverTarget);
    $('error').textContent=plan.error||(cleared||done?'':plan.mana>w.mana?'Need '+plan.mana+' mana. Walk for 1 or wait for 2.':'');
    $('error').hidden=!$('error').textContent;
    $('cast').disabled=$('preview').disabled=!canCast();
    $('price').textContent=plan.error?'':plan.mana+' mana · '+plan.beats+(plan.beats===1?' beat':' beats');
    $('price').title='Maximum mana reserved · '+(plan.words||0)+' spoken words';
    $('reverse').disabled=plan.tree?.[0]!=='do';
    $('morePush').disabled=$('moreSpark').disabled=$('repeat').disabled=!!plan.error;
    $('repeat').hidden=!w.learned;
    const match=plan.tree?choices.findIndex(([,s])=>s===print(plan.tree)):-1;
    $('mobileName').textContent=quickNames[match]||'spell';
    for (const [i,b] of [...$('quick').children].entries()){
      b.setAttribute('aria-pressed',String(match===i));
    }
    $('paperTitle').textContent=w.paper?'One scroll':w.learned?'Twice learned':'Scroll spent';
    $('scrollText').hidden=!w.paper;$('paperActions').hidden=!w.paper;$('spent').hidden=w.paper;
    $('spent').textContent=w.learned?'Choose any spell and tap × Twice to repeat it.':'A curl of ash is all that remains.';
    document.querySelectorAll('[data-act]').forEach(b=>{
      b.disabled=done||(b.dataset.act==='b'&&cleared)||(b.dataset.act==='t'&&!(w.witch.hp&&w.troll.hp));
    });
    $('over').hidden=!done;
    if(done){
      $('outcome').textContent=v.goal;$('epitaph').textContent=v.time+' beats · '+v.mage.hp+' life left';
      $('again').textContent=v.result==='won'?'Play again':'Retry';
    }
    const last=history[0],report=$('report');
    $('logTitle').textContent=preview?'If you cast':last?'Last move':'First move';
    if(preview)report.textContent=describe(v);
    else if(last)report.textContent=describe({events:last.events});
    else report.textContent=[
      'The troll stands one shove from water. Try Preview, then swap the spell’s two effects.',
      'Copper runs beneath your boots. Where will the current go when you cast?',
      'The witch guards the rune. Aim at her and try Blink to take her place.'
    ][w.room];
    traces(v);
  }
  let hoverTarget=-1;
  function noteHover(p){
    if(p<0){$('coat').textContent=w.mage.cell+' · '+w.mage.coat;return;}
    const id=['mage',...enemyIds].find(k=>w[k].hp&&w[k].pos===p);
    const cell=String.fromCharCode(65+p%15)+(1+Math.floor(p/15));
    const tile={'=':'Copper','~':'Water','.':'Stone','#':'Wall','>':'Stairs'}[w.map[p]];
    $('coat').textContent=cell+' · '+(id?id+' / ':'')+tile;
  }
  $('board').onpointermove=e=>{if(e.pointerType!=='mouse')return;
    const p=art.locate(e);if(p===hoverTarget)return;hoverTarget=p;art.hover(p);if(!preview)noteHover(p);
    if(trace&&!trace.pin)showTrace(causeAt(p));
  };
  $('board').onpointerleave=()=>{hoverTarget=-1;art.hover(-1);if(!preview)noteHover(-1);if(trace)showTrace(trace.pin);};
  $('board').onclick=e=>{
    if(preview){const id=causeAt(art.locate(e));if(id)pin(trace.pin===id?0:id);else setPreview(false);return;}
    const p=art.locate(e),foe=enemyIds.find(id=>w[id].hp&&w[id].pos===p);
    if(foe){if(foe!==w.aim)take('t');return;}
    const cmd={'-15':'w','15':'s','-1':'a','1':'d'}[p-w.mage.pos];
    if(cmd)take(cmd);
  };
  for(const id of enemyIds){
    CellarArt.portrait($(id).querySelector('canvas'),id);
    $(id).onclick=()=>{if(id!==w.aim)take('t');};
  }
  for(const button of document.querySelectorAll('[data-act]'))button.onclick=()=>take(button.dataset.act);
  $('reverse').onclick=()=>edit('reverse');$('morePush').onclick=()=>edit('push');
  $('moreSpark').onclick=()=>edit('spark');$('repeat').onclick=()=>edit('repeat');
  $('resetSpell').onclick=()=>choose(selected);$('source').onscroll=syncScroll;
  $('source').oninput=()=>{cancelPreview();setInk();render();};
  $('source').onfocus=()=>{if(preview)setPreview(false);};
  $('preview').onclick=()=>setPreview(!preview);$('cast').onclick=cast;
  $('floor').onchange=()=>{start($('floor').selectedIndex);$('floor').blur();};
  $('again').onclick=$('retry').onclick=()=>start(w.room);
  $('next').onclick=()=>start((w.room+1)%3);
  $('guide').onclick=()=>{
    $('notes').showModal();$('notes').querySelector('article').scrollTop=0;
  };
  $('inside').onclick=()=>{
    $('studio').open=true;$('notes').showModal();$('studio').scrollIntoView({block:'start'});
  };
  $('history').onclick=()=>{
    const entries=$('entries');entries.replaceChildren();
    function line(tag,text,kind=''){const el=document.createElement(tag);el.textContent=text;el.className=kind;entries.append(el);}
    const items=history.slice();
    if(preview){
      const f=game.view(game.apply(state,$('source').value));
      items.unshift({cmd:$('source').value,events:f.events,peek:true});
    }
    if(!items.length)line('p','Cast or move to start your journal.');
    for(const m of items){
      line('h3',m.peek?'Preview':m.start===m.end?'Beat '+m.start:'Beats '+m.start+'–'+m.end);
      line('code',m.cmd);
      let last;
      for(const [t,,,msg,cause] of m.events){
        if(cause&&last!==cause[0]){
          line('code',(cause[1]==='mage'?'@':'W')+' '+print(cause[3]),cause[1]);
          last=cause[0];
        }
        line('div',(t+1)+' · '+msg);
      }
    }
    entries.scrollTop=0;$('journal').showModal();
  };
  for(const btn of document.querySelectorAll('.dismiss'))btn.onclick=()=>btn.closest('dialog').close();
  document.addEventListener('click',e=>{
    if(e.target.tagName==='DIALOG'&&e.target.open)e.target.close();
    if(e.detail&&e.target.closest('button'))e.target.closest('button').blur();
  });
  window.addEventListener('keydown',e=>{
    if(document.querySelector('dialog[open]'))return;
    if(e.target===$('source')){
      if(e.key==='Escape')e.target.blur();
      if(e.key==='Enter'&&(e.ctrlKey||e.metaKey)){e.preventDefault();e.target.blur();cast();}
      return;
    }
    if(e.altKey||e.ctrlKey||e.metaKey||e.target.tagName==='SELECT')return;
    if(e.target.tagName==='BUTTON'&&['Enter',' '].includes(e.key))return;
    const key=e.key.toLowerCase();
    if(['arrowleft','arrowup','arrowright','arrowdown',' '].includes(key))e.preventDefault();
    if(e.repeat)return;
    const cmd={arrowleft:'a',arrowright:'d',arrowup:'w',arrowdown:'s'}[key]||key;
    if(['w','a','s','d','b','l','r','t','g','.'].includes(cmd))take(cmd);
    else if(cmd===' '&&!preview){held=true;setPreview(true);}
    else if(cmd==='f')art.cycle();
    else if(cmd==='['||cmd===']')stepTrace(cmd==='['?-1:1);
    else if(cmd==='escape'){cancelPreview();render();}
    else if(cmd==='enter')cast();
    else if(/^[1-6]$/.test(cmd))choose(Number(cmd)-1);
    else if(cmd==='x')start(w.room);
    else if(cmd==='n')$('next').click();
    else if(cmd==='?')$('guide').click();
  });
  function release(){if(held){held=false;setPreview(false);}}
  window.addEventListener('keyup',e=>{if(e.key===' ')release();});
  window.addEventListener('blur',release);
  start(0);
})();
