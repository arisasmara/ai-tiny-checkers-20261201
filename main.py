import os,json,urllib.request as u
U=os.environ.get('MAKEFUN_ENV_URL','')
Q=['abcdefgh'[(i%4)*2+i//4%2]+str(i//4+1) for i in range(32)]
D=[]
for i in range(32):
 a=i//4;f=i%4*2+a%2;e=[]
 for x,y in((1,1),(1,-1),(-1,1),(-1,-1)):
  s=-1;j=-1
  r=a+x;c=f+y
  if 0<=r<8 and 0<=c<8:s=4*r+(c-r%2)//2
  r=a+2*x;c=f+2*y
  if 0<=r<8 and 0<=c<8:j=4*r+(c-r%2)//2
  e.append((s,j))
 D.append(e)
V=[[0]*32 for _ in range(5)]
for i in range(32):
 a=i//4;f=i%4*2+a%2
 V[3][i]=100+5*a+(2 if f in(3,4) else 0)+(2 if a==0 else 0)
 V[4][i]=150+(3 if 2<=f<=5 and 2<=a<=5 else 0)
V[1]=[-V[3][31-i] for i in range(32)];V[0]=[-V[4][31-i] for i in range(32)]
M={'.':0,'b':1,'B':2,'w':-1,'W':-2}
S=[0];C=[0];T={};N=[0];B=32768;KL=[None]*64;H={}
class X(Exception):pass
def J(b,s,w,v,h,c,o):
 z=range(4) if abs(v)==2 else (0,1) if w>0 else (2,3)
 f=0
 for d in z:
  m,j=D[s][d]
  if j>=0 and b[m]*w<0 and b[j]==0:
   f=1;e=b[m];b[s]=0;b[m]=0;b[j]=v
   if abs(v)==1 and (j//4==7 if w>0 else j//4==0):
    b[j]=2*w;o.append((h+[j],c+[(m,e)]));b[j]=0
   else:J(b,j,w,v,h+[j],c+[(m,e)],o);b[j]=0
   b[m]=e;b[s]=v
 if not f and c:o.append((h,c))
def K(b,w):
 o=[]
 for s,v in enumerate(b):
  if v*w>0:J(b,s,w,v,[s],[],o)
 return o
def G(b,w):
 o=K(b,w)
 if o:return o
 for s,v in enumerate(b):
  if v*w>0:
   z=range(4) if abs(v)==2 else (0,1) if w>0 else (2,3)
   for d in z:
    m,_=D[s][d]
    if m>=0 and b[m]==0:o.append(([s,m],[]))
 return o
def A(b,m,w):
 h,c=m;v=b[h[0]];S[0]-=V[v+2][h[0]];b[h[0]]=0
 for x,e in c:S[0]-=V[e+2][x];b[x]=0
 q=v
 if abs(v)==1 and (h[-1]//4==7 if w>0 else h[-1]//4==0):q=2*w
 b[h[-1]]=q;S[0]+=V[q+2][h[-1]];C[0]-=len(c)
 return v
def Z(b,m,w,v):
 h,c=m;q=b[h[-1]];S[0]-=V[q+2][h[-1]];b[h[-1]]=0
 for x,e in c:S[0]+=V[e+2][x];b[x]=e
 b[h[0]]=v;S[0]+=V[v+2][h[0]];C[0]+=len(c)
def E(w):
 s=S[0];k=16-C[0]
 if k>0:s+=s*k//32
 return s*w
def Qs(b,w,a,e,q,y):
 N[0]+=1
 if N[0]>B:raise X
 s=E(w)
 if s>=e:return e
 if s>a:a=s
 if q<=0:return a
 m=G(b,w)
 if not m:return -10000+y
 if not m[0][1]:return a
 m.sort(key=lambda x:len(x[1]),reverse=True)
 for mv in m:
  v=A(b,mv,w);s=-Qs(b,-w,-e,-a,q-1,y+1);Z(b,mv,w,v)
  if s>=e:return e
  if s>a:a=s
 return a
def F(b,w,d,a,e,y):
 N[0]+=1
 if N[0]>B:raise X
 if d<=0:return Qs(b,w,a,e,8,y)
 k=(tuple(b),w);t=T.get(k);n=None
 if t and t[0]>=d:
  n=t[3];s=t[1];f=t[2]
  if f==0:return s
  if f==1 and s>=e:return s
  if f==2 and s<=a:return s
 m=G(b,w)
 if not m:return -10000+y
 m.sort(key=lambda x:(x==n,x==KL[y*2],x==KL[y*2+1],len(x[1]),H.get(x[0][0]*32+x[0][-1],0)),reverse=True)
 o=a;g=-10**9;z=None
 for mv in m:
  v=A(b,mv,w);s=-F(b,-w,d-1,-e,-a,y+1);Z(b,mv,w,v)
  if s>g:g=s;z=mv
  if s>a:a=s
  if a>=e:
   KL[y*2+1]=KL[y*2];KL[y*2]=mv
   if not mv[1]:k=mv[0][0]*32+mv[0][-1];H[k]=H.get(k,0)+d
   break
 T[k]=(d,g,1 if g>=e else 2 if g<=o else 0,z)
 return g
def R(b,w):
 m=G(b,w)
 if len(m)==1:return m[0]
 N[0]=0;best=m[0]
 for d in range(1,13):
  try:
   a=-10**9;bb=None
   for mv in sorted(m,key=lambda x:(x==best,len(x[1])),reverse=True):
    v=A(b,mv,w);s=-F(b,-w,d-1,-10**9,-a,1);Z(b,mv,w,v)
    if s>a:a=s;bb=mv
   best=bb
  except X:break
 return best
def P(p,o):
 q=u.Request(U+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
 with u.urlopen(q) as y:return json.load(y)
def main():
 if not U:print('no MAKEFUN_ENV_URL');return
 while 1:
  g=P('/game',{})
  if g.get('status')=='done':break
  if g.get('status')=='your_move':
   t=g['position'].split();b=[M[c] for c in t[0]];w=1 if t[1]=='b' else -1
   S[0]=sum(V[p+2][i] for i,p in enumerate(b));C[0]=sum(1 for p in b if p)
   mv=R(b,w);s=''.join(Q[i] for i in mv[0])
   try:P('/move',{'game':g['game'],'move':s})
   except Exception:
    g=P('/game',{})
    if g.get('legal_moves'):P('/move',{'game':g['game'],'move':g['legal_moves'][0]})
main()
