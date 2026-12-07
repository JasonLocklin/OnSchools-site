"""A smaller copy of the base map's tiles: zoom levels up to MAXZOOM, only the features and attributes that R/basemap.R draws (change both
together). The browser enlarges the deepest level. At 12 the maps look like level 14's: 361 MB instead of 2.3 GB; at 11
the side streets are gone.
    uv run --no-project --with pmtiles python prepare_tiles.py IN.pmtiles OUT.pmtiles 12"""
import sys, gzip, collections
from pmtiles.reader import Reader, MmapSource, all_tiles
from pmtiles.writer import write
from pmtiles.tile import zxy_to_tileid
KEEP={b"earth",b"landuse",b"water",b"roads",b"boundaries"}; KEYS={b"kind",b"kind_detail",b"is_tunnel"}
PARK={b"park",b"national_park",b"nature_reserve",b"protected_area",b"forest",b"wood",b"golf_course",b"cemetery"}
KINDS={b"landuse":PARK,b"roads":{b"minor_road",b"major_road",b"highway"}}
def rd(b,p):
    r=s=0
    while True:
        c=b[p]; p+=1; r|=(c&127)<<s
        if c<128: return r,p
        s+=7
def wr(n):
    o=bytearray()
    while n>127: o.append(n&127|128); n>>=7
    o.append(n); return bytes(o)
def fields(b):
    p=0
    while p<len(b):
        k,p=rd(b,p); w=k&7
        if w==0: v,p=rd(b,p)
        elif w==2: n,p=rd(b,p); v=b[p:p+n]; p+=n
        elif w==5: v=b[p:p+4]; p+=4
        else: v=b[p:p+8]; p+=8
        yield k>>3,w,v
def ld(f,v): return wr(f<<3|2)+wr(len(v))+v
def vi(f,v): return wr(f<<3)+wr(v)
def packed(b):
    p=0; o=[]
    while p<len(b): v,p=rd(b,p); o.append(v)
    return o
def layer(b):
    name=None; keys=[]; vals=[]; feats=[]; ext=None; ver=None
    for f,w,v in fields(b):
        if f==1: name=v
        elif f==2: feats.append(v)
        elif f==3: keys.append(v)
        elif f==4: vals.append(v)
        elif f==5: ext=v
        elif f==15: ver=v
    if name not in KEEP: return b""
    text=lambda i: next((v for f,w,v in fields(vals[i]) if f==1),None)
    nk={}; nv={}; out=[]
    for ft in feats:
        tags=[]; typ=geo=None
        for f,w,v in fields(ft):
            if f==2: tags=packed(v)
            elif f==3: typ=v
            elif f==4: geo=v
        kv={keys[tags[i]]:tags[i+1] for i in range(0,len(tags),2)}
        kind=text(kv[b"kind"]) if b"kind" in kv else None
        if name in KINDS and kind not in KINDS[name]: continue
        if name==b"water" and typ!=3: continue
        if name==b"roads" and b"is_tunnel" in kv: continue
        if name==b"roads" and kind==b"minor_road" and b"kind_detail" in kv and text(kv[b"kind_detail"])==b"service": continue
        need={b"landuse":[b"kind"],b"roads":[b"kind"],b"boundaries":[b"kind_detail"]}.get(name,[])
        t=[]
        for k in need:
            if k in kv: t+= [nk.setdefault(k,len(nk)), nv.setdefault(vals[kv[k]],len(nv))]
        out.append(ld(2,(ld(2,b"".join(map(wr,t))) if t else b"")+vi(3,typ)+ld(4,geo)))
    if not out: return b""
    return ld(3,vi(15,ver or 2)+ld(1,name)+b"".join(out)+b"".join(ld(3,k) for k in nk)+b"".join(ld(4,v) for v in nv)+(vi(5,ext) if ext else b""))
def main(src,dst,mz):
    with open(src,"rb") as f, write(dst) as w:
        get=MmapSource(f); r=Reader(get); h=r.header(); meta=r.metadata(); size=collections.Counter(); raw=collections.Counter(); cache={}; n=0
        for (z,x,y),data in all_tiles(get):
            if z>mz: break
            raw[z]+=len(data)
            t=cache.get(data) if len(data)<400 else None
            if t is None:
                t=gzip.compress(b"".join(layer(v) for f_,w_,v in fields(gzip.decompress(data)) if f_==3),9,mtime=0)
                if len(data)<400: cache[data]=t
            assert {v for f_,w_,l in fields(gzip.decompress(t)) for k_,x_,v in fields(l) if k_==1 and x_==2}<=KEEP
            size[z]+=len(t); w.write_tile(zxy_to_tileid(z,x,y),t); n+=1
        h["max_zoom"]=mz; h["center_zoom"]=min(h.get("center_zoom",0),mz)
        meta["vector_layers"]=[dict(l,fields={},maxzoom=min(l.get("maxzoom",mz),mz)) for l in meta.get("vector_layers",[]) if l["id"].encode() in KEEP]
        w.finalize(h,meta)
    print(n,"tiles"); [print("z%d %.1f -> %.1f MB"%(z,raw[z]/1e6,size[z]/1e6)) for z in sorted(size)]
main(sys.argv[1],sys.argv[2],int(sys.argv[3]))
