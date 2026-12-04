import json as J,os,sys,urllib.request as U
E=os.environ.get('MAKEFUN_ENV_URL')or sys.exit('no env')
def P(a,b):
 try:
  with U.urlopen(U.Request(E+a,data=J.dumps(b).encode(),headers={'content-type':'application/json'}))as r:return J.load(r)
 except Exception as e:sys.exit(str(e))
FA=0x101010101010101;FH=FA<<7;M=(1<<64)-1
SP=[[(d,s+d)for d in(7,9,-7,-9)if 0<=s+d<64 and abs((s+d)%8-s%8)==1]for s in range(64)]
JP=[[(d,m,m+d)for d,m in SP[s]if 0<=m+d<64 and abs((m+d)%8-m%8)==1]for s in range(64)]
CB=(0,3,6,8,8,6,3,0)
N=[0];TT={};HH=[0]*4096;BUD=35000 ;I=-10**9   
class T(Exception):pass
def nm(s):return chr(97+s%8)+str(s//8+1)
def pr(s):
 B=[0,0,0,0]
 for i,c in enumerate(s):
  if c!='.':B['bBwW'.index(c)]|=1<<(2*i+(i//4&1))
 return B
def jp(B,w,s,p,c,o):
 f=0;K=(B[w*2+1]>>s)&1;e=B[2-w*2]|B[3-w*2];z=B[0]|B[1]|B[2]|B[3];R=7-7*w
 for d,m,l in JP[s]:
  if(K or(w==0 and d>0)or(w==1 and d<0))and(e>>m)&1 and not(z>>l)&1:
   f=1;C=B[:];v=1<<m;pi=w*2+K;C[pi]&=~(1<<s);C[2-w*2]&=~v;C[3-w*2]&=~v
   cr=not K and l//8==R
   C[w*2+(K or cr)]|=1<<l
   if cr:o.append((p+[l],c|v,1))
   else:jp(C,w,l,p+[l],c|v,o)
 if not f and len(p)>1:o.append((p,c,0))
def cp(B,w):
 o=[]
 for pi in(w*2,w*2+1):
  b=B[pi]
  while b:
   s=(b&-b).bit_length()-1;b&=b-1;jp(B,w,s,[s],0,o)
 return o
def st(B,w):
 e=(~(B[0]|B[1]|B[2]|B[3]))&M;o=[];R=7-7*w
 for pi in(w*2,w*2+1):
  b=B[pi];K=pi==w*2+1
  while b:
   s=(b&-b).bit_length()-1;b&=b-1
   for d,t in SP[s]:
    if(K or(w==0 and d>0)or(w==1 and d<0))and(e>>t)&1:o.append(([s,t],0,not K and t//8==R))
 return o
def gn(B,w):
 o=cp(B,w)
 return o if o else st(B,w)
def mo(B,w):
 e=(~(B[0]|B[1]|B[2]|B[3]))&M;m=B[w*2];k=B[w*2+1]
 if w==0:d=(m&~FA)<<7|(m&~FH)<<9
 else:d=(m&~FH)>>7|(m&~FA)>>9
 d|=(k&~FA)<<7|(k&~FH)<<9|(k&~FH)>>7|(k&~FA)>>9
 return(d&e).bit_count()
def ev(B,w):
 c=[x.bit_count()for x in B];n=sum(c);ph=min(max(n-8,0),8);mt=(c[0]-c[2])*100+(c[1]-c[3])*185;sc=mt;E=0
 for pi,b in enumerate(B):
  while b:
   s=(b&-b).bit_length()-1;b&=b-1
   q=s^56*(pi>1);r=q//8;f=q%8;u=7-abs(2*r-7)
   if pi%2:E+=(15-u-CB[f])*(pi-2)
   v=((r*5 if pi%2==0 else u*5)+CB[f])+(8-ph)*(3*r if pi%2==0 else u+CB[f])//8+8*(pi%2<1)*(r<1)
   sc+=v if pi<2 else -v
 mb=mo(B,0)-mo(B,1);sc+=mb*(5+(ph<4)*3)
 if ph<4 and mt:sc+=2*E
 sc+=30*((mt>=100)-(mt<=-100))
 sc+=11-10*w
 return sc*(1-2*w)
def ap(B,w,mv):
 p,c,cr=mv;C=B[:];pi=w*2+((B[w*2+1]>>p[0])&1)
 C[pi]&=~(1<<p[0]);C[2-w*2]&=~c;C[3-w*2]&=~c
 C[w*2+(pi-w*2 or cr)]|=1<<p[-1]
 return C
def qs(B,w,a,b):
 N[0]+=1
 if N[0]>BUD:raise T
 v=ev(B,w)
 if v>=b:return b
 if v>a:a=v
 for mv in cp(B,w):
  v=-qs(ap(B,w,mv),1-w,-b,-a)
  if v>=b:return b
  if v>a:a=v
 return a
def sr(B,w,d,a,b,pl):
 N[0]+=1
 if N[0]>BUD:raise T
 if d<=0:return qs(B,w,a,b)
 k=(*B,w);t=TT.get(k);a0=a
 if t and t[0]>=d:
  if t[2]==0:return t[1]
  if t[2]==1:a=max(a,t[1])
  else:b=min(b,t[1])
  if a>=b:return t[1]
 ms=gn(B,w)
 if not ms:return pl-9999
 bm=None
 if t:
  for m in ms:
   if m[0]==t[3]:bm=m;break
 ms.sort(key=lambda m:(m is not bm,-m[1].bit_count(),-HH[m[0][0]<<6|m[0][-1]]))
 bv=I
 for i,m in enumerate(ms):
  z=m[1]!=0
  if i==0:v=-sr(ap(B,w,m),1-w,d-1,-b,-a,pl+1)
  else:
   r=1 if d>=3 and i>=3 and not z else 0
   v=-sr(ap(B,w,m),1-w,d-1-r,-a-1,-a,pl+1)
   if v>a:v=-sr(ap(B,w,m),1-w,d-1,-b,-a,pl+1)
  if v>bv:bv=v;bm=m
  if bv>a:a=bv
  if a>=b:
   if not z:HH[m[0][0]<<6|m[0][-1]]+=d*d
   break
 fl=0 if a0<bv<b else 1 if bv>=b else 2
 if len(TT)>200000:TT.clear()
 TT[k]=(d,bv,fl,bm[0])
 return bv
def ch(B,w):
 ms=gn(B,w);bm=ms[0];N[0]=0;d=0
 if len(ms)==1:return ms[0]
 try:
  while 1:
   d+=1;a=I
   ms.sort(key=lambda m:m is not bm)
   for i,m in enumerate(ms):
    if i==0:v=-sr(ap(B,w,m),1-w,d-1,I,-a,1)
    else:
     v=-sr(ap(B,w,m),1-w,d-1,-a-1,-a,1)
     if v>a:v=-sr(ap(B,w,m),1-w,d-1,-10**9,-a,1)
    if v>a:a=v;bm=m
 except T:pass
 return bm
if __name__=='__main__':
 while 1:
  g=P('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   q=g['position'].split();w=0 if q[1]=='b' else 1
   mv=ch(pr(q[0]),w)
   g=P('/move',{'game':g['game'],'move':''.join(nm(s)for s in mv[0])}) 
