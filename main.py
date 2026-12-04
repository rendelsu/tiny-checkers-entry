import os,json,urllib.request as U
E=os.environ['MAKEFUN_ENV_URL']
def P(p,d):
 return json.load(U.urlopen(U.Request(E+p,data=json.dumps(d).encode())))
S=[];N=[];V=[[0]*32 for _ in[0]*4];I=10**9
for i in range(32):
 r,k=divmod(i,4);f=2*k+(r&1);S.append(chr(97+f)+str(r+1));n=[];c=min(f,7-f)+min(r,7-r);m=6*(2<=f<=5)
 V[0][i]=100+6*r+2*r*r+m+5*(r==0);V[1][i]=205+3*c
 for dr,dc in((-1,-1),(-1,1),(1,-1),(1,1)):
  a,b=[y*4+x//2 if 0<=y<8 and 0<=x<8 else -1 for y,x in((r+dr,f+dc),(r+2*dr,f+2*dc))]
  n.append((a,b))
 N.append(n)
V[2]=V[0][::-1];V[3]=V[1];J=lambda p:''.join(S[i] for i in p)
def bits(x):
 while x:b=x&-x;yield b.bit_length()-1;x^=b
def gen(B,s):
 m=B[2*s];k=B[2*s+1];e=B[2-2*s]|B[3-2*s];o=m|k|e;caps=[];pr=7-7*s
 def dfs(q,m,k,e,path,cap):
  occ=m|k|e;fd=0;kg=k>>q&1
  for d in range(4):
   if not kg and d//2==s:continue
   a,b=N[q][d]
   if b<0 or not e>>a&1 or occ>>b&1:continue
   fd=1;e2=e^(1<<a)
   if kg:dfs(b,m,k^(1<<q)^(1<<b),e2,path+[b],cap+[a])
   elif b//4==pr:caps.append((path+[b],cap+[a],1))
   else:dfs(b,m^(1<<q)^(1<<b),k,e2,path+[b],cap+[a])
  if not fd and cap:caps.append((path,cap,0))
 for q in bits(m|k):dfs(q,m,k,e,[q],[])
 if caps:return caps
 mv=[]
 for q in bits(m|k):
  kg=k>>q&1
  for d in range(4):
   if not kg and d//2==s:continue
   a,b=N[q][d]
   if a>=0 and not o>>a&1:mv.append(([q,a],[],(not kg)*(a//4==pr)))
 return mv
def ap(B,s,mv,sc):
 path,cap,cr=mv;B=list(B);q,z=path[0],path[-1];sg=1-2*s
 sl=2*s+(B[2*s+1]>>q&1);sc-=sg*V[sl][q];B[sl]^=1<<q
 ns=2*s+(cr or sl%2);B[ns]|=1<<z;sc+=sg*V[ns][z]
 for a in cap:
  es=2-2*s+(B[3-2*s]>>a&1);B[es]^=1<<a;sc+=sg*V[es][a]
 return B,sc
def mob(B,s):
 m=B[2*s];k=B[2*s+1];e=B[2-2*s]|B[3-2*s];o=m|k|e;c=0
 for q in bits(m|k):
  kg=k>>q&1
  for d in range(4):
   if not kg and d//2==s:continue
   a,b=N[q][d]
   if a>=0 and(not o>>a&1 or b>=0 and e>>a&1 and not o>>b&1):c+=1
 return c
TT={};ND=BD=MC=0;KL=[None]*64
def order(mv,tm,B,s,ply):return sorted(mv,key=lambda m:(m!=tm,m!=KL[ply&63],-sum(V[2-2*s+(B[3-2*s]>>a&1)][a] for a in m[1])-m[2]*9))
def qs(B,s,nc,sc,a,b,ply):
 global ND;ND+=1
 if ND>BD:raise EOFError
 mv=gen(B,s)
 if not mv:return -99999+ply
 if not mv[0][1]:
  p=sc*(1-2*s);return p+p*(24-sum(map(int.bit_count,B)))//24+4*(mob(B,s)-mob(B,1-s))
 best=-I
 for m in order(mv,None,B,s,ply):
  B2,sc2=ap(B,s,m,sc);v=-qs(B2,1-s,0,sc2,-b,-a,ply+1)
  if v>best:best=v
  if v>a:a=v
  if a>=b:break
 return best
def sr(B,s,nc,sc,d,a,b,ply):
 global ND;ND+=1
 if ND>BD:raise EOFError
 if nc>=40:return 0
 if d<=0:return qs(B,s,nc,sc,a,b,ply)
 key=(*B,s);t=TT.get(key);tm=t and t[3]
 if t and t[0]>=d:
  if t[1]==0:return t[2]
  if t[1]==1:a=max(a,t[2])
  else:b=min(b,t[2])
  if a>=b:return t[2]
 mv=gen(B,s)
 if not mv:return -99999+ply
 mv=order(mv,tm,B,s,ply);best=-I;bm=mv[0];a0=a
 for i,m in enumerate(mv):
  B2,sc2=ap(B,s,m,sc);nc2=0 if m[1] else nc+1
  if i==0:v=-sr(B2,1-s,nc2,sc2,d-1,-b,-a,ply+1)
  else:
   r=(d>2 and i>3 and not m[1])
   v=-sr(B2,1-s,nc2,sc2,d-1-r,-a-1,-a,ply+1)
   if a<v<b:v=-sr(B2,1-s,nc2,sc2,d-1,-b,-a,ply+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=b:
   if not m[1]:KL[ply&63]=m
   break
 TT[key]=(d,(best>=b)+2*(best<=a0),best,bm)
 return best
def choose(g):
 global ND,BD,MC
 p=g['position'].split();B=[0,0,0,0]
 for i,ch in enumerate(p[0]):
  if ch!='.':B['bBwW'.index(ch)]|=1<<i
 s=p[1]!='b';nc=int(p[2]);legal=g['legal_moves'];mv=gen(B,s)
 if len(mv)==1:return J(mv[0][0])
 n=sum(map(int.bit_count,B));BD=14000 if n>14 else(11000 if n>8 else 16000)
 BD//=4 if MC>900 else 2 if MC>400 else 1
 MC+=1;ND=0;sc=sum((1-2*(sl>1))*V[sl][i] for sl in range(4) for i in bits(B[sl]));best=mv[0]
 try:
  d=1
  while 1:
   a=-I;cur=None
   for m in order(mv,best,B,s,0):
    B2,sc2=ap(B,s,m,sc);v=-sr(B2,1-s,0 if m[1] else nc+1,sc2,d-1,-I,-a,1)
    if v>a:a=v;cur=m
   best=cur;d+=1
   if ND>BD:break
 except EOFError:pass
 z=J(best[0])
 return z if z in legal else legal[0]
def main():
 g=P('/game',{})
 while g['status']!='done':
  g=P('/move',{'game':g['game'],'move':choose(g)})if g['status']=='your_move'else P('/game',{})
main()
