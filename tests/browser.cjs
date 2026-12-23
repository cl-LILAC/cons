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
assert.equal(game.view(game.start(0)).describeCell(56),'L4  W Witch / = copper');
assert.equal(game.view(game.start(2)).describeCell(67),'H5  W Witch / * rune / . floor');
const packets=fs.readFileSync('build/scenes.bin');
let state,count=0,offset=0;
for (const line of fs.readFileSync('build/replays.txt','utf8').trimEnd().split('\n')) {
  const cmd=line.split('|')[0];
  state=cmd.startsWith('@')?game.start(Number(cmd[1])):game.apply(state,cmd);
  const world=game.view(state);
  const actual=snapshot(cmd,world);
  for(const id of [0,...world.causes.map(c=>c[0])]){
    const [pixels,mage,witch,rune,lead]=world.scene(id);
    const bytes=Buffer.from([id+1,mage+1,witch+1,rune+1,lead+1,...pixels]);
    assert.equal(bytes.length,1625);
    assert.ok(packets.subarray(offset,offset+bytes.length).equals(bytes),'scene row '+(count+1)+' cause '+id);
    offset+=bytes.length;
  }
  assert.equal(actual,line,'row '+(count+1)+'\n'+actual+'\n'+line);
  count++;
}
assert.equal(offset,packets.length);
console.log(count+' states and '+offset/1625+' complete scene packets match SBCL.');
