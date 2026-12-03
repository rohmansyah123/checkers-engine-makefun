import json,os,sys,urllib.request
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
Z=100000
ST=[[-1]*4 for _ in range(32)];JU=[[-1]*4 for _ in range(32)]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  if 0<=r+a<8 and 0<=f+b<8:ST[q][d]=(r+a)*4+(f+b)//2
  if 0<=r+2*a<8 and 0<=f+2*b<8:JU[q][d]=(r+2*a)*4+(f+2*b)//2
PM=[0]*32;PK=[0]*32
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;v=[0,0,2,4,7,11,16,0][r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6) else 4 if f==4 else 0
 PM[q]=v;PK[q]=3*(min(f,7-f)+min(r,7-r))-6
def ni(s):return (ord(s[1])-49)*4+(ord(s[0])-97)//2
def gn(b,w,k,sd):
 us=b if sd==0 else w;th=w if sd==0 else b;oc=us|th;cr=0xF0000000 if sd==0 else 15;mf=0 if sd==0 else 2;out=[]
 def jp(st,q,kg,o2,t2,tk):
  a=False
  for d in range(4 if kg else 2):
   dd=d if kg else mf+d;L=JU[q][dd]
   if L<0 or o2>>L&1:continue
   md=ST[q][dd]
   if not t2>>md&1:continue
   a=True;t=tk|1<<md
   if not kg and cr>>L&1:out.append((st,L,t,1))
   else:jp(st,L,kg,o2&~(1<<md),t2&~(1<<md),t)
  if not a and tk and (st,q,tk,0) not in out:out.append((st,q,tk,0))
 m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;jp(q,q,k>>q&1,oc&~l,th,0)
 if out:return out
 m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;kg=k>>q&1
  for d in range(4 if kg else 2):
   dd=d if kg else mf+d;t=ST[q][dd]
   if t>=0 and not oc>>t&1:out.append((q,t,0,1 if not kg and cr>>t&1 else 0))
 return out
def ev(b,w,k,sd):
 s=0;n=0
 for m,v in((b,100),(w,-100)):
  x=m
  while x:
   l=x&-x;q=l.bit_length()-1;x^=l;n+=1
   if k>>q&1:s+=v*7//4+(PK[q] if v>0 else -PK[31-q])
   else:s+=v+(PM[q] if v>0 else -PM[31-q])
 return (s+s*(24-n)//96) if sd==0 else -(s+s*(24-n)//96)
def ap(b,w,k,sd,mv):
 f,t,c,cr=mv;u=b if sd==0 else w;h=w if sd==0 else b
 u2=u^(1<<f)|(1<<t);h2=h&~c;k2=k&~c&~(1<<f)
 if cr or k>>f&1:k2|=1<<t
 return (u2,h2,k2) if sd==0 else (h2,u2,k2)
T={};N=[0];U=16000
class A(Exception):pass
def sr(b,w,k,sd,d,a,be,pl,q):
 N[0]+=1
 if N[0]>U:raise A
 if q>=40:return 0
 y=(b,w,k,sd);e=T.get(y)
 if e and e[0]>=d:
  s=e[1]
  if s>90000:s-=pl
  elif s<-90000:s+=pl
  if e[2]==0:return s
  if e[2]==1 and s>=be:return s
  if e[2]==2 and s<=a:return s
 mv=gn(b,w,k,sd)
 if not mv:return -Z+pl
 if d<=0 and not mv[0][2]:return ev(b,w,k,sd)
 tm=e[3] if e else None
 if tm and tm in mv:mv.remove(tm);mv.insert(0,tm)
 elif len(mv)>1:mv.sort(key=lambda z:(-z[2].bit_count(),-bool(k&z[2]),-z[3]))
 a0=a;bs=-Z-1;bm=mv[0]
 for z in mv:
  b2,w2,k2=ap(b,w,k,sd,z)
  s=-sr(b2,w2,k2,1-sd,d-1,-be,-a,pl+1,q+1 if not z[2] else 0)
  if s>bs:bs=s;bm=z
  if s>a:a=s
  if a>=be:break
 s=bs+(pl if bs>90000 else -pl if bs<-90000 else 0)
 T[y]=(d,s,0 if a0<bs<be else 1 if bs>=be else 2,bm)
 return bs
def post(p,body):
 r=urllib.request.Request(E+p,data=json.dumps(body).encode())
 with urllib.request.urlopen(r) as x:return json.load(x)
def ch(pos,legal):
 if len(legal)==1:return legal[0]
 p0=pos.split()[0];b=w=k=0
 for i,c in enumerate(p0):
  if c=='b':b|=1<<i
  elif c=='B':b|=1<<i;k|=1<<i
  elif c=='w':w|=1<<i
  elif c=='W':w|=1<<i;k|=1<<i
 sd=0 if pos.split()[1]=='b' else 1;q=int(pos.split()[2]);rt=[]
 for mv in legal:
  sq=[ni(mv[i:i+2]) for i in range(0,len(mv),2)];c=0
  for x,y in zip(sq,sq[1:]):
   if abs(x//4-y//4)==2:c|=1<<(x//4+y//4)//2*4+((x%4)*2+x//4%2+(y%4)*2+y//4%2)//4
  rt.append((mv,(sq[0],sq[-1],c,1 if not k>>sq[0]&1 and (sq[-1]>=28 if sd==0 else sq[-1]<4) else 0)))
 bs=-Z-1;best=rt[0][0];N[0]=0
 for d in range(1,13):
  sc=[];bd=-Z-1
  try:
   for mv,z in rt:
    b2,w2,k2=ap(b,w,k,sd,z)
    s=-sr(b2,w2,k2,1-sd,d-1,-Z-1,Z+1 if bd==-Z-1 else -bd,1,q+1 if not z[2] else 0)
    sc.append((s,mv))
    if s>bd:bd=s
  except A:break
  sc.sort(key=lambda t:-t[0]);best=sc[0][1];bs=sc[0][0]
  o={m:s for s,m in sc};rt.sort(key=lambda t:-o.get(t[0],-Z-1))
  if bs>90000:break
 return best
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
