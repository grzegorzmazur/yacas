import sys,functools,http.server,threading,glob,os,json,collections
sys.path.insert(0,'cyacas/xeus-yacas/test'); import test_lite as T
D=os.environ.get('DIR','variants'); T.BROWSER=os.environ.get('BR','safari'); N=int(os.environ.get('N','12'))
open(D+'/d.html','w').write('<!DOCTYPE html><meta charset=utf-8>')
s=http.server.ThreadingHTTPServer(('127.0.0.1',0),functools.partial(T.Handler,directory=D)); threading.Thread(target=s.serve_forever,daemon=True).start()
u=f'http://127.0.0.1:{s.server_port}/'; b=T.start_browser(); b.set_script_timeout(120)
C=['Echo("a")','1<0','Factor(x^6-1)','Integrate(x) x*Exp(-x)','Solve(x^2-x-1==0,x)','Simplify((x^2-1)/(x-1))','D(x) Sin(x)^2/x','Integrate(x) x^2','Taylor(x,0,5) Exp(x)']
W=r'''onmessage=async e=>{const [u,n,c]=e.data; try{importScripts(u+n+'.js'); const m=await createE({locateFile:f=>u+f}); m._start(); const r=c.map(q=>{const p=m.stringToNewUTF8(q); return m.UTF8ToString(m._evaluate(p))}); postMessage(r)}catch(q){postMessage('EXC '+q)}}'''
try:
    b.get(u+'d.html'); print(b.execute_script('return navigator.userAgent'))
    ref=None
    for f in sorted(glob.glob(D+'/*.js')):
        n=os.path.basename(f)[:-3]; res=[]
        for k in range(N):
            r=b.execute_async_script("const [src,a,done]=arguments; const w=new Worker(URL.createObjectURL(new Blob([src]))); const t=setTimeout(()=>{w.terminate();done('TIMEOUT')},40000); const fin=x=>{clearTimeout(t);w.terminate();done(x)}; w.onmessage=e=>fin(e.data); w.onerror=e=>fin('onerror '+e.message); w.postMessage(a)",W,[u,n,C]); res.append(json.dumps(r))
        first=collections.Counter()
        good=json.load(open('.diag/expected.json')); bad=[json.loads(r) for r in res if json.loads(r)!=good]
        print(f'{n} worker: {len(bad)} of {N} wrong', collections.Counter(str(x)[:60] if not isinstance(x,list) else 'wrong at '+C[next(i for i in range(len(C)) if x[i]!=good[i])] for x in bad), flush=True)
        res=[]
        for k in range(N):
            b.get(u+'d.html')
            r=b.execute_async_script("const [u,n,c,done]=arguments; const s=document.createElement('script'); s.src=u+n+'.js'; s.onload=async()=>{try{const m=await createE({locateFile:f=>u+f}); m._start(); done(c.map(q=>m.UTF8ToString(m._evaluate(m.stringToNewUTF8(q)))))}catch(q){done('EXC '+q)}}; document.head.append(s)",u,n,C); res.append(r)
        print(f'{n} page: {sum(r!=good for r in res)} of {N} wrong', collections.Counter(str(r)[:60] for r in res if r!=good), flush=True)
finally: b.quit()
