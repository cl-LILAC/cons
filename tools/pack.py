"""Make one offline HTML file, including the corresponding JSCL sources."""
import base64
import html
from pathlib import Path
root = Path(__file__).resolve().parents[1]
web = root / 'web'
compiler = root / 'build' / 'compiler'
document = (web / 'page.html').read_text()
for key, path in [('STYLE',web / 'ink.css'), ('BRIDGE',web / 'bridge.js'), ('ART',web / 'art.js'),
                  ('UI',web / 'ui.js'), ('RUNTIME',compiler / 'dist/jscl.js'), ('ENGINE',compiler / 'dist/cellar.js')]:
    code = path.read_text()
    assert '</script' not in code.lower()
    document = document.replace('%%'+key+'%%', code)
def download(path, name, text):
    data = base64.b64encode(path.read_bytes()).decode()
    return '<a href="data:application/octet-stream;base64,'+data+'" download="'+name+'">'+html.escape(text)+'</a>'
credits = download(compiler / 'COPYING', 'COPYING.txt', 'JSCL license') + ' · ' + download(
    root / 'build/compiler.tgz', 'jscl-228857f.tar.gz', 'JSCL sources (228857f)')
out = root / 'previews' / 'index.html'
out.parent.mkdir(exist_ok=True)
out.write_text(document.replace('%%CREDITS%%', credits))
print(out, out.stat().st_size, 'bytes')
