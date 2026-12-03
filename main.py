import os,json,urllib.request as U
XY=[(2*(i%4)+i//4%2,i//4) for i in range(32)];NM=[chr(97+x)+str(y+1) for x,y in XY]
DR=[(-1,-1),(1,-1),(-1,1),(1,1)];V=(0,100,175);NB=[];JB=[];PST=[];KP=[];MR=[]
for x,y in XY:
 NB.append([4*(y+dy)+(x+dx)//2 if -1<x+dx<8 and -1<y+dy<8 else -1 for dx,dy in DR]);JB.append([4*(y+2*dy)+(x+2*dx)//2 if -1<x+2*dx<8 and -1<y+2*dy<8 else -1 for dx,dy in DR])
 PST.append(y*7+(y==6)*12+(y==0)*4+(2<=x<=5 and 2<=y<=5)*4);KP.append((7-abs(2*x-7)-abs(2*y-7))//2);MR.append(4*(7-y)+x//2)
TT={};KILL={};HIST={};NODES=0;BUDGET=9999
def D(p,s):return range(4) if abs(p)==2 else ((2,3) if s>0 else (0,1))
def G(b,s):
 caps=[];far=7*(s>0)
 def cap(bd,pos,path,taken):
  ext=0;p=bd[pos]
  for d in D(p,s):
   mid=NB[pos][d];land=JB[pos][d]
   if land>=0 and bd[mid]*s<0 and bd[land]==0:
    ext=1;nb=list(bd);nb[pos]=0;nb[mid]=0;pr=abs(p)==1 and XY[land][1]==far;nb[land]=2*s if pr else p
    if pr:caps.append((path+(land,),taken+(mid,),1))
    else:cap(tuple(nb),land,path+(land,),taken+(mid,))
  if taken and not ext:caps.append((path,taken,0))
 for i,p in enumerate(b):
  if p*s>0:cap(b,i,(i,),())
 if caps:return caps
 quiet=[]
 for i,p in enumerate(b):
  if p*s>0:
   for d in D(p,s):
    t=NB[i][d]
    if t>=0 and b[t]==0:quiet.append(((i,t),(),abs(p)==1 and XY[t][1]==far))
 return quiet
def A(b,s,m):
 nb=list(b);p=nb[m[0][0]];nb[m[0][0]]=0
 for t in m[1]:nb[t]=0
 nb[m[0][-1]]=2*s if m[2] else p;return tuple(nb)
def E(b,s,nc):
 sc=0;mat=0;tot=0
 for i,p in enumerate(b):
  if p:
   tot+=1;ap=abs(p);v=V[ap]+(KP[i] if ap==2 else PST[i] if p>0 else PST[MR[i]]);g=1 if p*s>0 else -1;sc+=g*v;mat+=g*V[ap]
 sc+=mat*(24-tot)//24;return sc-sc*nc//(45 if sc>0 else 55)
def O(b,ms,ply,ttm):
 return sorted(ms,key=lambda m:-(10**6*(m==ttm)+(10**5+sum(V[abs(b[t])] for t in m[1])*10 if m[1] else 0)+50000*m[2]+40000*(m in KILL.get(ply,()))+HIST.get(m[0],0)))
def S(b,s,nc,depth,alpha,beta,ply):
 global NODES;NODES+=1
 if NODES>BUDGET:raise StopIteration
 if nc>=40:return 0
 key=(b,s*40+nc);ttm=None;a0=alpha;b0=beta
 if depth>0:
  ent=TT.get(key)
  if ent:
   ttm=ent[2]
   if ent[0]>=depth and ent[1] is not None:return ent[1]
 ms=G(b,s)
 if not ms:return -10**5+ply
 if depth<=0 and not ms[0][1]:return E(b,s,nc)+len(ms)*2
 ms=O(b,ms,ply,ttm);best=-10**9;bestm=ms[0];static=None
 for idx,m in enumerate(ms):
  if idx and depth==1 and not m[1] and not m[2] and (static:=E(b,s,nc)+len(ms)*2 if static is None else static)+110<=alpha:continue
  nd=0 if depth<=0 else depth-1+(len(m[1])>1 or m[2])
  v=-S(A(b,s,m),-s,0 if m[1] else nc+1,nd,-beta,-alpha,ply+1)
  if v>best:best=v;bestm=m
  if v>alpha:alpha=v
  if alpha>=beta:
   if not m[1]:KILL[ply]=[m]+[x for x in KILL.get(ply,[]) if x!=m][:1];HIST[m[0]]=HIST.get(m[0],0)+depth*depth
   break
 if depth>0:TT[key]=(depth,best if a0<best<b0 else None,bestm)
 return best
def M(m):return ''.join(NM[i] for i in m[0])
def C(st):
 legal=st.get('legal_moves') or []
 if len(legal)<2:return legal[0] if legal else ''
 q=st['position'].split();b=tuple((0,1,2,-1,-2)['.bBwW'.index(c)] for c in q[0]);s=(q[1]=='b')*2-1;nc=int(q[2])
 cand=[m for m in G(b,s) if M(m) in legal]
 if not cand:return legal[0]
 if len(cand)==1:return M(cand[0])
 cand=O(b,cand,0,None);best=cand[0]
 global NODES,TT,KILL,HIST;NODES=0;TT={};KILL={};HIST={}
 try:
  for depth in range(1,15):
   alpha=-10**9;cur=best;curv=-10**9
   for m in O(b,cand,0,best):
    v=-S(A(b,s,m),-s,0 if m[1] else nc+1,depth-1,-10**9,-alpha,1)
    if v>curv:curv=v;cur=m
    if v>alpha:alpha=v
   best=cur
   if NODES>7500:break
 except StopIteration:pass
 return M(best)
BASE=os.getenv('MAKEFUN_ENV_URL')
def P(path,obj):
 req=U.Request(BASE+path,data=json.dumps(obj).encode(),headers={'Content-Type':'application/json'});return json.load(U.urlopen(req))
if __name__=='__main__':
 st=P('/game',{})
 while st.get('status')!='done':
  if st.get('status')=='your_move':
   try:mv=C(st)
   except Exception:mv=st['legal_moves'][0]
   try:st=P('/move',{'game':st['game'],'move':mv})
   except Exception:st=P('/game',{})
  elif st.get('status')=='over':st=P('/game',{})
  else:break
