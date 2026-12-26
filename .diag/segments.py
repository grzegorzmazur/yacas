import sys,functools,http.server,threading,os,json,collections
sys.path.insert(0,'cyacas/xeus-yacas/test'); import test_lite as T
def start():
    if T.BROWSER!='iphone': return T.start_browser()
    from selenium import webdriver
    o=webdriver.SafariOptions(); o.set_capability('platformName','iOS'); o.set_capability('safari:useSimulator',True); o.set_capability('safari:deviceType','iPhone')
    return webdriver.Safari(options=o)
D=os.environ.get('DIR','variants'); T.BROWSER=os.environ.get('BR','safari'); N=int(os.environ.get('N','12'))
SEG=[int(x) for x in os.environ.get('SEG','0').split(',')]
open(D+'/d.html','w').write('<!DOCTYPE html><meta charset=utf-8>')
s=http.server.ThreadingHTTPServer(('127.0.0.1',0),functools.partial(T.Handler,directory=D)); threading.Thread(target=s.serve_forever,daemon=True).start()
u=f'http://127.0.0.1:{s.server_port}/'; b=start(); b.set_script_timeout(120)
C=['Echo("a")','1<0','Factor(x^6-1)','Integrate(x) x*Exp(-x)','Solve(x^2-x-1==0,x)','Simplify((x^2-1)/(x-1))','D(x) Sin(x)^2/x','Integrate(x) x^2','Taylor(x,0,5) Exp(x)']
DEEP=['MaxEvalDepth(100000)','10 # f(0) <-- 0','20 # f(n_IsPositiveInteger) <-- 1+f(n-1)','f(100)','f(300)','f(1000)','f(3000)','TrapError(f(100000),GetCoreError())','1+1','Integrate(x) x*Exp(-x)','x:=a','y:=a','For(i:=0,i<20000,i++) [x:={x};y:={y};]','TrapError([x=y;1;],2)','TrapError([ToString() Write(x);1;],2)','TrapError([Subst(a,b) x;1;],2)','x:=a','y:=a','For(i:=0,i<1500,i++) [x:={x};y:={y};]','x=y','Length(ToString() Write(x))','Length(ToString() Write(Subst(a,b) x))','1+1']
W=r'''onmessage=async e=>{const [u,n,c,d,seg]=e.data; let res; console.error=x=>res&&res('EXC '+x); try{
 if(!('Suspending' in WebAssembly)) {postMessage({r:'NO JSPI'}); return}
 importScripts(u+n+'.js'); const m=await createE({locateFile:f=>u+f,done:x=>res(x)}); const call=f=>new Promise(r=>{res=r;f()}); if(seg) m._set_sizes(16*1024,seg*1024);
 const go=async q=>{try{return await call(()=>m._evaluate(m.stringToNewUTF8(q)))}catch(x){return 'EXC '+x}};
 let t=performance.now(); await call(()=>m._start()); const t0=performance.now()-t;
 t=performance.now(); const r=[]; for(const q of c) r.push(await go(q)); const t1=performance.now()-t; const sw=0;
 t=performance.now(); const r2=[]; for(let k=0;k<5;k++) for(const q of c) r2.push(await go(q)); const t2=performance.now()-t;
 const x=[]; for(const q of d) x.push((await go(q)).slice(0,60)+' @'+0);
 postMessage({r,r2,x,t:[t0,t1,t2].map(Math.round),sw})
}catch(q){postMessage({r:'EXC '+q})}}'''
good=json.load(open('.diag/expected.json'))
try:
    b.get(u+'d.html'); print(b.execute_script('return navigator.userAgent'),flush=True)
    for n in os.environ.get('NAMES','jspi').split(','):
      for seg in SEG:
        bad=collections.Counter(); bad2=0; ts=[]; xs=collections.Counter(); sw=0
        for k in range(N):
            r=b.execute_async_script("const [src,a,done]=arguments; const w=new Worker(URL.createObjectURL(new Blob([src]))); const t=setTimeout(()=>{w.terminate();done({r:'TIMEOUT'})},20000); const fin=x=>{clearTimeout(t);w.terminate();done(x)}; w.onmessage=e=>fin(e.data); w.onerror=e=>fin({r:'onerror '+e.message}); w.postMessage(a)",W,[u,n,C,DEEP,seg])
            if r['r']!=good:
                if isinstance(r['r'],str): bad[r['r'][:80]]+=1
                else:
                    i=next(i for i in range(len(C)) if r['r'][i]!=good[i]); bad['wrong at '+C[i]+': '+r['r'][i][:60]]+=1
            if 't' in r:
                bad2+= r['r2']!=good*5; ts.append(r['t']); xs[json.dumps(r['x'])]+=1; sw=r['sw']
        print(f'{n} segment {seg}: {sum(bad.values())} of {N} wrong, later {bad2} wrong, switches {sw}', dict(bad), 'ms', [sorted(t[i] for t in ts)[len(ts)//2] for i in range(3)] if ts else '', flush=True)
        for x,c in xs.most_common(3): print('    ',c,'x',x,flush=True)
finally: b.quit()
