import sys,functools,http.server,threading,json,time,os
sys.path.insert(0,'cyacas/xeus-yacas/test'); import test_lite as T
from selenium.common.exceptions import TimeoutException
SITE=os.environ.get('SITE','site'); T.BROWSER=os.environ.get('BR','safari')
open(SITE+'/diag.html','w').write('<!DOCTYPE html><meta charset=utf-8>')
s=http.server.ThreadingHTTPServer(('127.0.0.1',0),functools.partial(T.Handler,directory=SITE)); threading.Thread(target=s.serve_forever,daemon=True).start()
u=f'http://127.0.0.1:{s.server_port}/'
b=T.start_browser(); b.set_script_timeout(60)
W=r'''onmessage=async e=>{const r=[]; try{
 const js=()=>{let n=0; const f=()=>{n++;f()}; let x=''; try{f()}catch(q){x=String(q).slice(0,60)} return n+' '+x}; r.push('js '+js(), 'js '+js());
 importScripts(e.data+'xeus/yacas/bin/xyacas.js');
 let mem; const m=await createXeusModule({instantiateWasm:(im,cb)=>{fetch(e.data+'xeus/yacas/bin/xyacas.wasm').then(r=>r.arrayBuffer()).then(b=>WebAssembly.instantiate(b,im)).then(({instance,module})=>{mem=instance.exports.memory||Object.values(instance.exports).find(q=>q instanceof WebAssembly.Memory);cb(instance,module)}).catch(q=>postMessage(['inst '+q])); return {}}});
 r.push('exports '+Object.keys(m).filter(k=>/probe|malloc|HEAP|stack/i.test(k)).join(','));
 
 {const d=2048, H=()=>new Int32Array(mem.buffer); for(let i=0;i<0;i++){H()[d>>2]=0; let x=''; try{m._yacas_probe_stack(d)}catch(q){x=String(q).slice(0,60)} r.push('probe '+H()[d>>2]+' '+x)}}
 r.push('js '+js());
}catch(q){r.push('ERR '+q)} postMessage(r)}'''
try:
    b.get(u+'diag.html'); print(b.execute_script('return navigator.userAgent'))
    print('worker',b.execute_async_script("const [src,u,done]=arguments; const w=new Worker(URL.createObjectURL(new Blob([src]))); w.onmessage=e=>done(e.data); w.onerror=e=>done('onerror '+e.message); w.postMessage(u)",W,u),flush=True)
    class X(T.LiteTest):
        def runTest(self): pass
    x=X(); x.browser=b; x.url=u; T.TIMEOUT=25
    def cells(name,cs):
        try: x.open_notebook(cs)
        except TimeoutException as e: print(name,'not started',str(e)[:120],flush=True); return
        time.sleep(12)
        for c in x.cells(): print(name,c[0],json.dumps([{k:(v if k!='data' else v.get('text/plain')) for k,v in o.items()} for o in c[1]])[:400],flush=True)
    cells('A',['1+1','Echo("a")','Factor(x^2-1)','x^2'])
    cells('B',['Integrate(x) x'])
    cells('C',['TrapError(Integrate(x) x,GetCoreError())','MaxEvalDepth(100000)'])
finally: b.quit()
