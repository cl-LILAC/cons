// This test runs with --disallow-code-generation-from-strings.
const fs = require('node:fs'), assert = require('node:assert/strict');
const runtime = require('../build/compiler/dist/jscl.js');
require('../build/compiler/dist/cellar.js');
const game = require('../web/bridge.js')(runtime);
function snapshot(cmd,w){
  const bodies=[w.mage,w.troll,w.witch].flatMap(m=>[m.hp,m.pos,+ (m.coat==='wet')]);
  return [cmd,w.time,w.mana,w.rune??'-',w.aim,w.result,+!!w.paper,+!!w.learned,w.goal,w.intent,w.trollIntent,w.heard??'-',
    bodies.join(',')+',',w.error??'-',w.events.map(e=>e[3]).join(' / ')].join('|');
}
let state,count=0;
for (const line of fs.readFileSync('build/replays.txt','utf8').trimEnd().split('\n')) {
  const cmd=line.split('|')[0];
  state=cmd.startsWith('@')?game.start(Number(cmd[1])):game.apply(state,cmd);
  const actual=snapshot(cmd,game.view(state));
  assert.equal(actual,line,'row '+(count+1)+'\n'+actual+'\n'+line);
  count++;
}
console.log(count+' browser states match SBCL.');
