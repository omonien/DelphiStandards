"""Compares DpiProbe dumps: analyze.py <baseline-dir (96 PPI)> <dir> [tag suffix, e.g. @sim336]."""
import json,sys,os
def load(d,tag):
    p=os.path.join(d,tag+'.json')
    return json.load(open(p,encoding='utf-8-sig')) if os.path.exists(p) else None
base=load(sys.argv[1],'Dfm96'); B={c['path']:c for c in base['controls']}
def cmp(d,tag,ppi_expected=None):
    x=load(d,tag)
    if not x: print(tag,'missing'); return
    f=x['formPixelsPerInch']/96
    print(f"\n== {tag}: winDpi={x['windowDpi']} currentPPI={x['currentPPI']} formPPI={x['formPixelsPerInch']} sf={x['scaleFactor']} client={x['client']} (exp {[round(640*f),round(400*f)]}) font={x['fontHeight']}/{x['fontSize']}pt@{x['fontPPI']} comps={[(c['class'],c['w']) for c in x['components']]} extras={x['extras']}")
    bad=0
    for c in x['controls']:
        b=B.get(c['path']); 
        if not b: continue
        msgs=[]
        for k in ('l','t','w','h','fontHeight'):
            e=b[k]*f
            if abs(c[k]-e)>1.0: msgs.append(f"{k}={c[k]} exp {e:g}")
        for k in ('defaultRowHeight','defaultColWidth','colWidth0','rowHeight0','itemHeight'):
            if k in c and abs(c[k]-b[k]*f)>1.0: msgs.append(f"{k}={c[k]} exp {b[k]*f:g}")
        for k in ('margins','padding','constraints','columnWidths'):
            if k in c and any(abs(a-bb*f)>1.0 for a,bb in zip(c[k],b[k])): msgs.append(f"{k}={c[k]} exp {[bb*f for bb in b[k]]}")
        if c['fontPPI']!=x['formPixelsPerInch']: msgs.append(f"fontPPI={c['fontPPI']}")
        if msgs: bad+=1; print('  ',c['path'].split('/')[-1],c['class'],'; '.join(msgs))
    print('   deviations:',bad,'of',len(x['controls']))
def code(d,tag):
    x=load(d,tag)
    if not x: return
    f=x['formPixelsPerInch']/96
    print(f"\n== {tag}: currentPPI={x['currentPPI']} formPPI={x['formPixelsPerInch']} client={x['client']} (exp {[round(640*f),round(368*f)]}) font={x['fontHeight']}@{x['fontPPI']} sf={x['scaleFactor']} extras={x['extras']}")
    for c in x['controls']:
        n=c['path']
        if any(n.split('/')[-1].startswith(p) for p in ('LabelTitleH','LabelTitleS','EditName','PanelHairline','Container','LabelBody_')):
            print(f"   {n:38s} l={c['l']:4d} t={c['t']:4d} w={c['w']:4d} h={c['h']:3d} font={c['fontHeight']:4d}/{c['fontSize']}pt@{c['fontPPI']} ppi={c['ppi']} sf={c['scaleFactor']}")
d=sys.argv[2]; sfx=sys.argv[3] if len(sys.argv)>3 else ''
for t in ('Dfm96','Dfm192','Dfm144','DfmBadTextHeight','DfmNoPPI','DfmFontSize','DfmUnscaled'): cmp(d,t+sfx)
for t in ('Dfm96Rows','CodeNew','CodeScaledNew','CodeNewThenScale','CodeNewThenScaleRowsLater'): code(d,t+sfx)
