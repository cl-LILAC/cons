// Only call precompiled entry points. Spells cross this boundary as ordinary strings.
function createCellar(runtime) {
  const I = runtime.internals;
  const entry = name => I.lisp_to_js(I.intern(name, 'CONS.CELLAR').fvalue);
  const start = entry('NEW-GAME'), apply = entry('ACT'), plan = entry('PLAN-SPELL');
  const describe = entry('DESCRIBE-ROOM'), square = entry('DESCRIBE-CELL'), ready = entry('INCANTATIONS');
  const scene = entry('SCENE'), causes = entry('CAUSES');
  function plain(x) {
    if (x instanceof I.Cons) {
      const values = [];
      for (; x instanceof I.Cons; x = x.$$jscl_cdr) values.push(plain(x.$$jscl_car));
      return values;
    }
    if (x instanceof I.Symbol) return x.name === 'NIL' ? null : x.name === 'T' ? true : x.name.toLowerCase();
    return I.lisp_to_js(x);
  }
  function plist(data) {
    const obj = {};
    for (let i=0; i<data.length; i+=2) obj[data[i]]=data[i+1];
    return obj;
  }
  function view(state) {
    const w = plist(plain(state));
    [w.goal,w.intent,w.trollIntent,w.conditions,w.heard] = plain(describe(state));
    ['mage','troll','witch'].forEach((key,i) => {
      const body = w[key] = plist(w[key]);
      [body.cell,body.coat] = w.conditions[i];
    });
    w.events ||= [];
    w.causes = plain(causes(state)) || [];
    w.describeCell = p => square(state,p);
    w.scene = (focus = 0) => plain(scene(state,focus));
    return w;
  }
  return {start, apply, view,
    plan: (source, learned=false) => plist(plain(plan(source.toLowerCase(),!!learned))),
    spells: learned => plain(ready(!!learned))};
}
if (typeof module !== 'undefined') module.exports = createCellar;
