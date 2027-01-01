import re,collections
st=None; t=None; why=''; tot=collections.Counter(); totm=collections.Counter(); seg=[]; mark=[]; ms=None; asg=None; assist=[]
for l in open('g1.txt'):
    m=re.search(r'Time=(\d+)',l)
    if not m: continue
    x=int(m[1])/1e6
    if 'GC concurrent mark phase' in l:
        if 'RangeBegin' in l: ms=x
        elif 'RangeEnd' in l and ms: mark.append((ms,x)); ms=None
    if 'mark assist' in l and re.search(r'G=1 |Goroutine\(1\)|GoID=1 ',l) and 'StateTransition' not in l:
        if 'RangeBegin' in l: asg=x
        elif 'RangeEnd' in l and asg: assist.append((asg,x)); asg=None
    g=re.search(r'StateTransition.*GoID=1 (\w+)->(\w+) Reason="([^"]*)"',l)
    if g:
        if t is not None and g[1]!='Undetermined': seg.append((t,x,g[1],why))
        t=x
        if g[2]=='Runnable' : why = g[3] or ('woken: '+why if g[1]=='Waiting' else '')
        elif g[2]=='Waiting': why=g[3]
        else: why=''
T=(seg[0][0],seg[-1][1]); ov=lambda a,b,iv:sum(max(0,min(b,d)-max(a,c)) for c,d in iv)
for a,b,s,w in seg: tot[s,w]+=b-a; totm[s,w]+=ov(a,b,mark)
M=sum(b-a for a,b in mark); print('run ms',round(T[1]-T[0]),'marking ms',round(M),'phases',len(mark),[round(b-a) for a,b in mark][:12]); print('assist range ms on request thread',round(sum(b-a for a,b in assist)),'n',len(assist),'longest',round(max((b-a for a,b in assist),default=0),1))
for k,v in tot.most_common(12): print(k,'total',round(v),'in marking',round(totm[k]))
# holds: everything but Running and voluntary sleep
hold=[(a,b,w) for a,b,s,w in seg if s=='Runnable' or (s=='Waiting' and w!='sleep')]
hold.sort(key=lambda h:h[0]-h[1]); print('longest holds',[(round(b-a,1),w,bool(ov(a,b,mark)>0)) for a,b,w in hold[:10]])
h=sorted((a,b) for a,b,_ in hold)
def util(w):  # least share of any window in which the thread was not held
    best=1
    for s in [a for a,_ in h]+[b-w for _,b in h]:
        if s<T[0] or s+w>T[1]: continue
        best=min(best,1-ov(s,s+w,[i for i in h if i[1]>s and i[0]<s+w])/w)
    return best
import bisect
print('least free share by window ms',{w:round(util(w),3) for w in (10,50,100,500)})
