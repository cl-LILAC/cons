"""Exercise the packed game in Firefox with a disposable, isolated profile."""
import base64
import json
import os
from pathlib import Path
import socket
import sys
import subprocess
import tempfile
import time

root = Path(__file__).resolve().parents[1]
gpu = '--gpu' in sys.argv
out = root / 'build' / ('webgl' if gpu else 'fallback')
out.mkdir(parents=True,exist_ok=True)
game = (root / 'previews/index.html').as_uri()


def play(port):
    for _ in range(100):
        try:
            client = socket.create_connection(('127.0.0.1', port), 5)
            break
        except OSError:
            time.sleep(.09)
    else:
        raise RuntimeError('Firefox did not start')
    client.settimeout(12)
    stream = client.makefile('rb')

    def read():
        size = b''
        while True:
            c = stream.read(1)
            if not c:
                raise EOFError('Firefox disconnected')
            if c == b':':
                return json.loads(stream.read(int(size)))
            size += c

    assert read()['marionetteProtocol'] == 3
    serial = 0

    def command(method, **data):
        nonlocal serial
        serial += 1
        packet = json.dumps([0, serial, 'WebDriver:' + method, data]).encode()
        client.sendall(str(len(packet)).encode() + b':' + packet)
        _, tag, error, result = read()
        assert tag == serial and not error, error
        return result

    def js(script):
        return command('ExecuteScript', script='return ('+script+')', args=[], newSandbox=False)['value']

    def snap(name):
        image = command('TakeScreenshot', full=False)['value']
        (out / (name + '.png')).write_bytes(base64.b64decode(image))

    def click(selector, u=.5, v=.5):
        x, y = js('(()=>{const r=document.querySelector(' + json.dumps(selector) +
                  ').getBoundingClientRect();return [Math.floor(r.x+r.width*'+str(u)+'),Math.floor(r.y+r.height*'+str(v)+')]})()')
        steps = [dict(type='pointerMove', x=x, y=y, duration=0, origin='viewport'),
                 dict(type='pointerDown', button=0), dict(type='pointerUp', button=0)]
        command('PerformActions', actions=[dict(type='pointer', id='mouse',
                parameters={'pointerType':'mouse'}, actions=steps)])

    def keys(seq, phases=('keyDown','keyUp')):
        steps = [dict(type=phase, value=key) for key in seq for phase in phases]
        command('PerformActions', actions=[dict(type='key', id='kb', actions=steps)])

    def resize(width, height):
        command('SetWindowRect', width=width, height=height, x=0, y=0)
        assert js('document.documentElement.scrollWidth<=innerWidth')

    def status():
        return js('["time","hp","mp","goal"].map(k=>document.getElementById(k).textContent)')

    def edit(text):
        js('(()=>{const s=document.querySelector("#source");s.value='+json.dumps(text)+
           ';s.dispatchEvent(new Event("input"))})()')

    command('NewSession', capabilities={'alwaysMatch':{}})
    resize(1320, 960)
    command('Navigate', url=game)
    assert js('document.querySelector("#quick").childElementCount') == 6
    for _ in range(90):
        if js('document.getElementById("board").dataset.backend || ""'):
            break
        time.sleep(.05)
    backend=js('document.getElementById("board").dataset.backend')
    assert backend == ('webgl2' if gpu else 'canvas'), backend
    print('Using',backend)
    initial = status()
    assert initial[:3] == ['00', '10', '8']
    snap('desk')
    js('document.querySelector("#inside").click()')
    assert js('document.querySelector("#notes").open && document.querySelector("#studio").open')
    sources = js('Array.from(document.querySelectorAll("#studio a[download]"),a=>[a.download,a.href.split(",")[1]])')
    paths = ['study/shaders.lisp', 'study/type.lisp', 'src/scene.lisp', 'study/renderer.lisp']
    assert [name for name, _ in sources] == [Path(path).name for path in paths]
    for path, (_, data) in zip(paths, sources):
        assert base64.b64decode(data) == (root / path).read_bytes()
    if (root / 'build/native-preview.png').exists():
        for _ in range(50):
            if js('document.querySelector("#studio img")?.naturalWidth === 1256'):
                break
            time.sleep(.05)
        else:
            raise AssertionError('Native Generix capture missing')
    snap('study')
    keys('\ue00c')
    assert not js('document.querySelector("#notes").open')
    assert status() == initial
    def compare_frame(name, mode):
        if not gpu:
            return
        # Read while the draw call is current, without preserving the framebuffer.
        # Compare the final sRGB bytes against the offscreen EGL proof.
        image = js("""(()=>{document.querySelector('[data-mode=MODE]').click();
            const canvas=document.querySelector('#board canvas'),gl=canvas.getContext('webgl2');
            const data=new Uint8Array(960*576*4);gl.readPixels(0,0,960,576,gl.RGBA,gl.UNSIGNED_BYTE,data);
            let raw='';for(let i=575;i>=0;i--)raw+=String.fromCharCode(...data.subarray(i*3840,(i+1)*3840));
            return btoa(raw);})()""".replace('MODE', mode))
        pixels=base64.b64decode(image)
        proof=(root/'build'/(name+'.rgba')).read_bytes()
        assert len(pixels)==len(proof)==960*576*4
        mean=sum(abs(a-b) for a,b in zip(pixels,proof))/len(proof)
        print(f'{name} native vs WebGL mean absolute channel error {mean:.4f}/255')
        assert mean < 1.5
        if mode == 'plain':
            assert pixels == proof
    compare_frame('cellar','still')
    compare_frame('plain','plain')
    click('[data-mode=plain]')
    assert js('document.getElementById("board").dataset.mode') == "plain"
    snap('unlit')
    keys('f')
    assert js('document.getElementById("board").dataset.mode') == ("live" if gpu else "still")
    assert status()==initial
    keys(' ', ['keyDown'])
    assert status()[:3] == ['02','8','4']
    compare_frame('arcs','still')
    snap('preview')
    assert js('document.querySelectorAll("#forms button").length')==4
    keys(']]')
    assert js('document.querySelector("#forms [aria-pressed=true]").className')=='mage'
    assert js('document.querySelector("#report").textContent.includes("15 tiles")')
    assert js('Array.from(document.querySelectorAll("#ink .traced"),s=>s.textContent).join("")')=="(spark target)"
    compare_frame('mage','still')
    snap('mine')
    # A press in the margin must leave the inspected expression intact.
    click('#board', .04, .5)
    assert js('document.querySelector("#forms [aria-pressed=true]").className')=='mage'
    # B5, the witch's victim, at column six in the padded view.
    click('#board', .25, .5)
    assert js('document.getElementById("coat").textContent.includes("B5  @ Mage")')
    assert js('document.querySelector("#forms [aria-pressed=true]").className')=='witch'
    click('#forms button:nth-child(2)')
    click('#forms button:nth-child(4)')
    assert js('document.querySelector("#forms [aria-pressed=true]").className')=='witch'
    assert js('document.querySelector("#report").textContent.includes("B5")')
    assert js('!document.querySelector("#ink .traced")')
    compare_frame('witch','still')
    snap('hers')
    click('#all')
    assert js('document.querySelector("#all").getAttribute("aria-pressed")')=='true'
    keys(' ', ['keyUp'])
    assert status() == initial
    assert js('document.getElementById("traces").hidden')
    click('#reverse')
    click('#preview')
    assert js('document.querySelector("#troll i").textContent') == '3 hp'
    click('#preview')
    assert status() == initial
    edit('(twice (spark target))')
    assert js('document.getElementById("cast").disabled')
    assert 'Study' in js('document.getElementById("error").textContent')
    edit('(push #.(quit))')
    assert js('document.getElementById("cast").disabled')
    assert status() == initial
    click('#quick button')
    click('#cast')
    assert status()[:3] == ['01','10','7']
    assert js('!document.querySelector("#rewrite").hidden')
    snap('chant')
    click('#rewrite')
    assert status()[:3] == ['02','10','7']
    assert js('document.querySelector("#troll i").textContent') == '0 hp'
    click('#history')
    assert js('document.querySelector("#entries").textContent.includes("15 tiles")')
    keys('\ue00c')
    click('[data-act="l"]')
    click('#quick button:nth-child(2)')
    click('#repeat')
    click('#cast')
    assert js('!document.querySelector("#go").hidden')
    snap('cleared')
    click('#go')
    assert status()[:3] == ['10','10','7']
    click('#go')
    assert status() == ['18','10','8','Escaped with the rune'], status()
    snap('won')
    click('#next')
    assert status()[0] == '00'
    keys('3\ue007ldd2')
    click('#repeat')
    keys('\ue007ddw2\ue007ddddddwwddd')
    assert status() == ['21','4','8','Escaped with the rune'], status()
    click('#next')
    keys('t6\ue007')
    assert 'Rune in hand' in status()[3]
    snap('blink')
    click('#forms button:last-child')
    assert js('Array.from(document.querySelectorAll("#ink .traced"),s=>s.textContent).join("")')=="(blink p)"
    keys('bwrdddrwwddd')
    assert status() == ['15','5','8','Escaped with the rune'], status()
    assert js('document.querySelector("#troll i").textContent') == '5 hp'
    assert js('document.querySelector("#witch i").textContent') == '2 hp'
    keys('xn....................')
    assert 'cellar takes' in status()[3]
    keys('x')
    assert status()==initial
    for width in [500, 675, 769, 900, 901, 1040, 1190, 1400]:
        resize(width, 875)
    resize(1230, 1030)
    wrapper = out / 'screens.html'
    wrapper.write_text('<!doctype html><style>body{display:flex;margin:0;gap:5px;background:#111}iframe{border:0}</style>' +
        ''.join(f'<iframe sandbox="allow-scripts allow-downloads" src="{game}" width="{w}" height="{h}"></iframe>'
                for w,h in [(390,844),(320,670),(428,880)]))
    command('Navigate',url=wrapper.as_uri())
    time.sleep(.6)
    snap('phone')
    assert js('document.querySelectorAll("iframe").length')==3
    command('DeleteSession')
    client.close()
    print('Firefox passed preview, exchange, editing, both scroll choices, all three exits, loss and retry.')


with tempfile.TemporaryDirectory(dir=out) as profile:
    with socket.socket() as port_socket:
        port_socket.bind(('127.0.0.1', 0))
        port = port_socket.getsockname()[1]
    Path(profile, 'user.js').write_text(f'user_pref("marionette.port", {port});\n'
        'user_pref("browser.shell.checkDefaultBrowser", false);\n'+
        ('' if gpu else 'user_pref("webgl.disabled", true);\n'))
    with (out / 'firefox.log').open('w') as log:
        proc = subprocess.Popen(['firefox','--no-remote',*(() if gpu else ('--headless',)),'--profile',profile,
            '--marionette','about:blank'],stdout=log,stderr=subprocess.STDOUT,
            env={**os.environ,'MOZ_HEADLESS_WIDTH':'1440','MOZ_HEADLESS_HEIGHT':'1040'})
        try:
            play(port)
        finally:
            proc.terminate()
            proc.wait(timeout=10)
