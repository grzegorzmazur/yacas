import os,sys,re
src=open('.diag/segments.py').read()
src=src[:src.index("C=['Echo")]
exec(src)
C=['Echo("a")','1<0','Factor(x^6-1)','Integrate(x) x*Exp(-x)','Solve(x^2-x-1==0,x)','Simplify((x^2-1)/(x-1))','D(x) Sin(x)^2/x','Integrate(x) x^2','Taylor(x,0,5) Exp(x)']
good=json.load(open('.diag/expected.json'))
W=r'''onmessage=async e=>{const [u,c,ev,rec,mode]=e.data; let res;
 console.error=x=>res&&res('EXC '+x);
 try{
 if(!('Suspending' in WebAssembly)) {postMessage({err:'NO JSPI'}); return}
 importScripts(u+'jspi.js'); const m=await createE({locateFile:f=>u+f,done:x=>res(x)}); m._set_sizes(ev*1024,rec*1024);
 const call=f=>new Promise(r=>{res=r;f()});
 const go=q=>call(()=>m._evaluate(m.stringToNewUTF8(q)));
 await call(()=>m._start());
 const calc=async()=>{const r=[]; for(const q of c) r.push(await go(q)); return r};
 const first=await calc(), out={}, depth={}; const t=performance.now();
 await go('10 # g(0,_op) <-- Eval(op)'); await go('20 # g(_n,_op) <-- g(n-1,op)');
 const build=async n=>{await go('xx:=a'); await go('yy:=a'); await go(`For(ii:=0,ii<${n},ii++) [xx:={xx};yy:={yy};]`); await go('ss:=a'); await go('tt:=a'); await go(`For(ii:=0,ii<${n},ii++) [ss:=UnList({ToAtom("+"),ss,b});tt:=UnList({ToAtom("+"),tt,b});]`)};
 const ops={equal:'xx=yy',print:'ToString() Write(xx)',printsum:'ToString() Write(ss)',equalsum:'ss=tt',subst:'Subst(a,b) xx',substsum:'Subst(a,b) ss',fullform:'ToString() FullForm(xx)',parse:n=>'"@"'};
 const one=async(k,n,lvl)=>{ if(k=='parse') return go('TrapError(['+'{'.repeat(n)+'a'+'}'.repeat(n)+';1;],2)'); if(k=='parsesum') return go('Length({'+'('.repeat(n)+'a'+')'.repeat(n)+'})'); return go(`TrapError([g(${lvl},Hold(${ops[k]}));1;],2)`)};
 const kind=r=>/^EXC/.test(r)?r.slice(0,60):/exhausted|\|2/.test(r)?'full':/\|1/.test(r)?'ok':r.slice(0,60);
 const names=['equal','equalsum','print','printsum','subst','substsum','fullform','parse','parsesum'];
 if(mode=='depth'){ for(const n of [100,200,300,400,500,600,800,1000,1300,1600,2000,3000]) { await build(n); for(const k of names) if(kind(await one(k,n,0))=='ok') depth[k]=n } }
 else { await build(4000); for(let rep=0;rep<3;rep++) for(const k of names) for(let lvl=0;lvl<=42;lvl+=3){ const r=kind(await one(k,4000,lvl)); out[k]=out[k]||{}; out[k][r]=(out[k][r]||0)+1; if(/^EXC/.test(r)) break; } }
 postMessage({first,last:await calc(),out,depth,t:Math.round(performance.now()-t)})
}catch(q){postMessage({err:'EXC '+q})}}'''
try:
    b.get(u+'d.html'); print(b.execute_script('return navigator.userAgent'),flush=True)
    b.set_script_timeout(200)
    def run(*a): return b.execute_async_script("const [src,a,done]=arguments; const w=new Worker(URL.createObjectURL(new Blob([src]))); const t=setTimeout(()=>{w.terminate();done({err:'TIMEOUT'})},40000); const fin=x=>{clearTimeout(t);w.terminate();done(x)}; w.onmessage=e=>fin(e.data); w.onerror=e=>fin({err:'onerror '+e.message}); w.postMessage(a)",W,[u,C,*a])
    for s in os.environ.get('SIZES','16:24,16:32,16:40,16:48,16:64,16:80,16:96,16:128').split(','):
        ev,rec=map(int,s.split(':'))
        if os.environ.get('MODE')=='depth': r=run(ev,rec,'depth'); print(s,r.get('err'),r.get('depth'),flush=True); continue
        n1=n2=0; tot=collections.Counter(); ts=[]
        for k in range(N):
            r=run(ev,rec,'stress')
            if 'err' in r: tot[r['err'][:80]]+=1; continue
            n1+=r['first']!=good; n2+=r['last']!=good; ts.append(r['t'])
            for op,c in r['out'].items():
                for kk,v in c.items(): tot[(op+' ' if kk!='full' else '')+kk]+=v
        print(f'{s}: calculations wrong before {n1}, after {n2} of {N};',dict(tot),'ms',sorted(ts)[len(ts)//2] if ts else '',flush=True)
finally: b.quit()
