import os,json,urllib.request as U
def S(r,f):
 return r*4+(f-(r&1))//2 if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
N=[[] for _ in range(32)];J=[[] for _ in range(32)];NM=[]
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2;NM.append("abcdefgh"[f]+str(r+1))
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  m=S(r+dr,f+df);l=S(r+2*dr,f+2*df)
  if m>=0:N[i].append(m)
  if m>=0 and l>=0:J[i].append((m,l,dr))
V=[];K=[]
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2
 V.append(100+5*r+(2 if 2<=f<=5 else 0)+(2 if r==0 else 0))
 K.append(150+(2 if 2<=f<=5 else 0))
def ev(b):
 s=0;n=0
 for i,p in enumerate(b):
  if p=='b':s+=V[i];n+=1
  elif p=='B':s+=K[i];n+=1
  elif p=='w':s-=V[31-i];n+=1
  elif p=='W':s-=K[31-i];n+=1
 a=abs(s);return(a+a*(24-n)//24)*(1 if s>=0 else -1)
def cp(b,i,pa,ta,o,sd):
 p=b[i];k=p in 'BW';en='wW' if sd=='b' else 'bB'
 for m,l,dr in J[i]:
  if not k:
   if sd=='b' and dr<0:continue
   if sd=='w' and dr>0:continue
  q=b[m]
  if q=='.' or q not in en or b[l]!='.':continue
  b[m]='.';b[l]=p;b[i]='.';pa.append(l);ta.append(m)
  if(p=='b' and l>=28)or(p=='w' and l<4):o.append((tuple(pa),tuple(ta)))
  else:
   z=len(o);cp(b,l,pa,ta,o,sd)
   if len(o)==z:o.append((tuple(pa),tuple(ta)))
  pa.pop();ta.pop();b[i]=p;b[l]='.';b[m]=q
def gc(b,sd):
 o=[];en='wW' if sd=='b' else 'bB';ow='bB' if sd=='b' else 'wW'
 for i,p in enumerate(b):
  if p not in ow:continue
  k=p in 'BW'
  for m,l,dr in J[i]:
   if k or(sd=='b' and dr>0)or(sd=='w' and dr<0):
    if b[m] in en and b[l]=='.':cp(b,i,[i],[],o,sd);break
 return o
def gn(b,sd):
 c=gc(b,sd)
 if c:return c
 o=[]
 for i,p in enumerate(b):
  if(sd=='b' and p in 'bB')or(sd=='w' and p in 'wW'):
   k=p in 'BW'
   for m in N[i]:
    if b[m]!='.':continue
    if not k:
     if sd=='b' and m//4<=i//4:continue
     if sd=='w' and m//4>=i//4:continue
    o.append(((i,m),()))
 return o
def ap(b,mv):
 pa,cc=mv;pc=b[pa[0]];b[pa[0]]='.';tk=[]
 for c in cc:tk.append((c,b[c]));b[c]='.'
 e=pa[-1];np=pc
 if pc=='b' and e>=28:np='B'
 elif pc=='w' and e<4:np='W'
 b[e]=np
 return(pc,tk)
def un(b,mv,inf):
 pa,cc=mv;pc,tk=inf;b[pa[0]]=pc;b[pa[-1]]='.'
 for c,ch in tk:b[c]=ch
TT={};KL=[[None,None] for _ in range(64)];HI={};ND=[0]
class BE(Exception):pass
def qs(b,sd,a,be,d):
 ND[0]+=1
 if ND[0]>=32768:raise BE
 st=ev(b)*(1 if sd=='b' else -1)
 if st>=be:return be
 if st>a:a=st
 if d<=0:return a
 for mv in gc(b,sd):
  inf=ap(b,mv);s=-qs(b,'w' if sd=='b' else 'b',-be,-a,d-1);un(b,mv,inf)
  if s>=be:return be
  if s>a:a=s
 return a
def sr(b,sd,dep,a,be,pl):
 ND[0]+=1
 if ND[0]>=32768:raise BE
 k=(tuple(b),sd);e=TT.get(k)
 if e and e[0]>=dep:return e[1]
 mv=gn(b,sd)
 if not mv:return-100000+pl
 if dep<=0:return qs(b,sd,a,be,8)
 tm=e[2] if e else None
 mv.sort(key=lambda m:(m==tm,m in KL[pl],len(m[1]),HI.get(m,0)),reverse=True)
 bs=-10**9;bm=None;os='w' if sd=='b' else 'b'
 for m in mv:
  inf=ap(b,m);s=-sr(b,os,dep-1,-be,-a,pl+1);un(b,m,inf)
  if s>bs:bs=s;bm=m
  if s>a:a=s
  if a>=be:
   if not m[1]:KL[pl][1]=KL[pl][0];KL[pl][0]=m;HI[m]=HI.get(m,0)+dep*dep
   break
 TT[k]=(dep,bs,bm)
 return bs
def best(b,sd):
 mv=gn(b,sd)
 if len(mv)==1:return mv[0]
 bm=mv[0];os='w' if sd=='b' else 'b';ND[0]=0
 for d in range(1,13):
  try:
   bs=-10**9;cb=bm;a=-10**9
   for m in mv:
    inf=ap(b,m);s=-sr(b,os,d-1,-10**9,-a,1);un(b,m,inf)
    if s>bs:bs=s;cb=m
    if s>a:a=s
   bm=cb
  except BE:break
 return bm
def post(u,o):
 r=U.Request(u,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
 with U.urlopen(r) as x:return json.load(x)
def main():
 bs=os.environ.get('MAKEFUN_ENV_URL')
 if not bs:return
 bs=bs.rstrip('/')
 while True:
  g=post(bs+'/game',{})
  if g.get('status')=='done':break
  while g.get('status')=='your_move':
   p=g['position'].split();b=list(p[0]);sd=p[1]
   mv=best(b,sd);ms=''.join(NM[s] for s in mv[0])
   try:g=post(bs+'/move',{'game':g['game'],'move':ms})
   except Exception:
    lm=g.get('legal_moves') or []
    ok=False
    for c in lm:
     try:g=post(bs+'/move',{'game':g['game'],'move':c});ok=True;break
     except Exception:continue
    if not ok:break
main()
