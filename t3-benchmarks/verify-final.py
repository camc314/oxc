"""Rebuild the headline numbers directly from the measured passes. Run from the evidence root."""
from pathlib import Path
from statistics import median
from itertools import pairwise
import json,sys
R=Path('runs')
def row(name,a,b,n):
    assert len(a)==len(b)==n, (name,len(a),len(b),n)
    assert all(x>0 for x in a+b)
    diffs=[100*(1-y/x) for x,y in zip(a,b)]
    print(f'| {name} | {median(a):,.2f} | {median(b):,.2f} | {100*(1-median(b)/median(a)):.2f}% | {median(diffs):.2f}% | {sum(d>0 for d in diffs)}/{n} |')

def fresh(title,base,candidate,tags,mode='raw',tokens=False,walk=False):
    x,y=[],[]
    for tag,n in tags:
        for label,out in [(base,x),(candidate,y)]:
            paths=list((R/tag).glob(f'{label}-{mode}-*.json'))
            assert len(paths)==n,(tag,label,n,len(paths))
            for i in range(n):
                sample=json.loads((R/tag/f'{label}-{mode}-{i}.json').read_bytes())
                assert sample['statements']==163777 and not sample['failures']
                ts=sample['elapsedMs']
                assert len(ts)==8662 and ts[-1]==sample['totalMs'] and all(a<=b for a,b in pairwise(ts))
                if tokens:assert sample['tokens']==15285009
                if walk:assert sample['checksum']==2075848451804
                out.append(sample['totalMs'])
    row(title,x,y,sum(n for _,n in tags))

def paired_log(title,base,candidate,paths,col,n,filterfn=lambda f:True):
    data={base:[],candidate:[]}
    for path in paths:
        rows=[line.split() for line in (R/path).read_text().splitlines()]
        for name,out in data.items():
            out.extend(float(f[col]) for f in rows if f[0]==name and filterfn(f))
    row(title,data[base],data[candidate],n)

def order(tag,n,labels):
    lines=[s.split() for s in (R/(tag+'.log')).read_text().splitlines() if s.startswith(tag+' raw ')]
    assert len(lines)==n*len(labels)
    for i in range(n):
        shift=i//2%len(labels)
        order=labels[shift:]+labels[:shift]
        assert [f[3] for f in lines if int(f[2])==i]==(order[::-1] if i%2 else order)

print('# Independent recalculation of Oxc timings\n')
print('All times are in ms. Positive changes mean faster. The last column counts lower trial times.\n')
print('| Comparison | Control median | Trial median | Change between medians | Median paired reduction | Wins |')
print('| --- | ---: | ---: | ---: | ---: | ---: |')
fresh('Main vs npm, raw','npm','head',[('combined',8)])
fresh('Main vs npm, default','npm','head',[('json-control',5)],'json')
fresh('Token preallocation vs upstream','tokenmain','tokenarray',[('tokenarray-normal',8),('tokenarray-reverse',8)],tokens=True)
fresh('Preallocation with traversal','tokenmain','tokenarray',[('walk-normal',4),('walk-reverse',4)],tokens=True,walk=True)
for name,mode,col,tags in [('Member decode CPU','decode',1,['member','member-reverse','currentmember','currentmember-back']),('Member warm elapsed','raw',2,['member','member-reverse','warmmember','warmmember-back'])]:
    paired_log(name,'head','member',[f'batch-{mode}-{tag}.log' for tag in tags],col,32)
fresh('Member original raw flag','head','member',[('member',6),('member-reverse',6),('member-confirm',12)])
fresh('Member current raw flag','head','member',[('currentmember',16)])
paired_log('Stack compact vs main','vectors','identstack',['estree-identstack.log'],2,12,lambda f:f[1]=='false' and f[3]=='1251033389')
paired_log('Stack ranges vs parent','stack','identstack',['estree-identstack-parent.log'],2,12,lambda f:f[1]=='true' and f[3]=='1498854290')
paired_log('Stack native vs main','head','identstack',['batch-binding-identstack-cross.log','batch-binding-identstack-back.log'],2,12)
fresh('Stack default JS','head','identstack',[('identstack',8)],'json')
paired_log('Async queue, 32,768 declarations','head','fifo',['fifo-pooled.log'],4,16,lambda f:f[1]=='32768' and f[5]=='32768')
if '--final' in sys.argv:
    for mode in ['json','raw']:
        assert (R/f'head-{mode}.sha').read_bytes()==(R/f'indentwords-{mode}.sha').read_bytes()
    paired_log('Indentation, Rust only','head','indentwords',['rust-indentwords-pooled.log'],1,32,lambda f:f[2]=='163773')
    paired_log('Indentation, native elapsed','head','indentwords',['batch-native-indentwords.log','batch-native-indentwords-back.log'],2,32)
    fresh('Indentation, fresh raw','head','indentwords',[('indentwords',10),('indentwords-back',10)])
    order('finalstandard',20,['npm','head','indentwords','member','memberindent'])
    for base,new in [('npm','head'),('npm','member'),('head','member'),('head','indentwords'),('member','indentwords'),('head','memberindent'),('member','memberindent'),('indentwords','memberindent')]:
        fresh('Final raw '+new+' vs '+base,base,new,[('finalstandard',20)])
    fresh('Indentation all raw rounds','head','indentwords',[('indentwords',10),('indentwords-back',10),('finalstandard',20)])
    group=['tokenmain','tokenarray','tokenmemberonly','tokenmembers']
    for trial,walk in [('finalcount',False),('finalwalk',True)]:
        order(trial,8,group[::-1] if walk else group)
        for i,j in [(0,1),(0,2),(0,3),(1,3),(2,3)]:
            fresh(trial+' '+group[j]+' vs '+group[i],group[i],group[j],[(trial,8)],tokens=True,walk=walk)
    for title,tag,prior,walk in [('Count, all rounds','finalcount','tokenarray',False),('Walk, all rounds','finalwalk','walk',True)]:
        n=4 if walk else 8
        fresh(title,'tokenmain','tokenarray',[(prior+'-normal',n),(prior+'-reverse',n)]+([] if walk else [('tokenchar',6)])+[(tag,8)],tokens=True,walk=walk)
    fresh('Member original flag, all rounds','head','member',[('member',6),('member-reverse',6),('member-confirm',12),('keymembers',8),('finalstandard',20)])

    if '--json' in sys.argv:
        order_json=[s.split() for s in (R/'finaljson.log').read_text().splitlines() if s.startswith('finaljson json ')]
        assert [f[3] for f in order_json]==['head','identstack','identstack','head']*3
        fresh('Final JSON writer vs main','head','identstack',[('finaljson',6)],'json')
        fresh('JSON writer vs main, all rounds','head','identstack',[('identstack',8),('finaljson',6)],'json')
    if '--confirm' in sys.argv:
        launches=[s.split()[3] for s in (R/'finalconfirm.log').read_text().splitlines() if s.startswith('finalconfirm raw ')]
        assert launches==['tokenmembers','tokenmain','tokenmain','tokenmembers']*4
        fresh('Combined tokens repeat','tokenmain','tokenmembers',[('finalconfirm',8)],tokens=True)
        fresh('Combined tokens across rounds','tokenmain','tokenmembers',[('finalcount',8),('finalconfirm',8)],tokens=True)
