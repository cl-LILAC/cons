"""Exercise the packed game in Firefox with a disposable, isolated profile."""
import base64
import json
import os
from pathlib import Path
import socket
import subprocess
import tempfile
import time

root = Path(__file__).resolve().parents[1]
out = root / 'build'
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

    def click(selector):
        x, y = js('(()=>{const r=document.querySelector(' + json.dumps(selector) +
                  ').getBoundingClientRect();return [Math.floor(r.x+r.width/2),Math.floor(r.y+r.height/2)]})()')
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
    initial = status()
    assert initial[:3] == ['00', '10', '8']
    snap('desk')
    keys(' ', ['keyDown'])
    assert status()[:3] == ['02','8','4']
    snap('preview')
    keys(' ', ['keyUp'])
    assert status() == initial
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
    command('DeleteSession')
    client.close()
    print('Firefox passed preview, exchange, editing, both scroll choices, all three exits, loss and retry.')


with tempfile.TemporaryDirectory(dir=out) as profile:
    with socket.socket() as port_socket:
        port_socket.bind(('127.0.0.1', 0))
        port = port_socket.getsockname()[1]
    Path(profile, 'user.js').write_text(f'user_pref("marionette.port", {port});\n'
        'user_pref("browser.shell.checkDefaultBrowser", false);\n')
    with (out / 'firefox.log').open('w') as log:
        proc = subprocess.Popen(['firefox','--no-remote','--headless','--profile',profile,
            '--marionette','about:blank'],stdout=log,stderr=subprocess.STDOUT,
            env={**os.environ,'MOZ_HEADLESS_WIDTH':'1440','MOZ_HEADLESS_HEIGHT':'1040'})
        try:
            play(port)
        finally:
            proc.terminate()
            proc.wait(timeout=10)
