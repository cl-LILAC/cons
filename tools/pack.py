"""Make one offline HTML file, including the corresponding JSCL sources."""
import base64
import html
import json
import subprocess
from pathlib import Path
root = Path(__file__).resolve().parents[1]
web = root / 'web'
compiler = root / 'build' / 'compiler'
build = root / 'build'
def image(name, mime):
    return 'data:image/' + mime + ';base64,' + base64.b64encode((build/name).read_bytes()).decode()
study = dict(lamps=(build/'lamps.frag').read_text(), letters=(build/'letters.frag').read_text(),
             glyphs=image('glyphs.png','png'),
             ink=[image('ink%d.webp'%i,'webp') for i in range(3)],
             bare=[image('bare%d.webp'%i,'webp') for i in range(3)])
document = (web / 'page.html').read_text().replace('%%STUDY%%', json.dumps(study))
for key, path in [('STYLE',web / 'ink.css'), ('BRIDGE',web / 'bridge.js'), ('ART',web / 'art.js'), ('LIGHT',web / 'light.js'),
                  ('UI',web / 'ui.js'), ('RUNTIME',compiler / 'dist/jscl.js'), ('ENGINE',compiler / 'dist/cellar.js')]:
    code = path.read_text()
    assert '</script' not in code.lower()
    document = document.replace('%%'+key+'%%', code)
def download(path, name, text):
    data = base64.b64encode(path.read_bytes()).decode()
    return '<a href="data:application/octet-stream;base64,'+data+'" download="'+name+'">'+html.escape(text)+'</a>'
native = ''
shot = build / 'native-preview.png'
if shot.exists():
    subprocess.run(['ffmpeg','-v','error','-threads','1','-i',str(shot),'-threads','1','-frames:v','1',
                    '-c:v','libwebp','-quality','96','-y',str(build/'native.webp')],check=True)
    native = '<img alt="CONS preview in its own Generix window" width="1256" height="862" src="'+image('native.webp','webp')+'">'
sources = ' · '.join(download(root/filename, Path(filename).name, title) for filename,title in [
    ('study/shaders.lisp','GLisp shaders'), ('study/type.lisp','ASCII type'),
    ('src/scene.lisp','Scene data'), ('study/renderer.lisp','Native graph')])
document = document.replace('%%NATIVE%%', native).replace('%%SOURCES%%', sources)
credits = download(compiler / 'COPYING', 'COPYING.txt', 'JSCL license') + ' · ' + download(
    root / 'build/compiler.tgz', 'jscl-228857f.tar.gz', 'JSCL sources (228857f)')
out = root / 'previews' / 'index.html'
out.parent.mkdir(exist_ok=True)
out.write_text(document.replace('%%CREDITS%%', credits))
print(out, out.stat().st_size, 'bytes')
assert out.stat().st_size < 5 * 1024 * 1024
