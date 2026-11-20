"""Author: Carter Schonwald. LLVM 20 bitcode -> Haskell LocalANF (checked subset).
Reads every definition. No function-name-specific lowering rules. Reject unknown
instructions instead of erasing them. Module keys are supplied explicitly.
"""
import argparse
import itertools
import json
import re
from pathlib import Path
import llvmlite.binding as llvm


def c(name, *args):
    return "(" + " ".join((name, *args)) + ")"


def ls(items):
    return "[" + ",".join(items) + "]"


def pairs(items):
    return c("M.fromList", ls("("+k+","+v+")" for k,v in items))


def typ(t):
    if str(t) == "ptr":
        return c("Ptr","0")
    if str(t) == "void":
        return "Void"
    if re.fullmatch(r"i[0-9]+",str(t)):
        return c("Bits",str(t)[1:])
    raise ValueError(f"unsupported type {t}")


def symbol(unit, v):
    if v.linkage.name in ("internal","private"):
        return c("Internal",c("UnitId",json.dumps(unit)),json.dumps(v.name))
    if v.linkage.name == "external":
        return c("External",json.dumps(v.name))
    raise ValueError(f"unsupported linkage: {v.linkage.name}")


def lower(unit, f, module, supply):
    fresh = lambda: c("V",str(next(supply)))
    label = lambda b: c("Label",json.dumps(b.name))
    ty = typ(f.global_value_type.get_function_return())
    blocks = list(f.blocks)
    assert blocks and all(b.name for b in blocks), "preserve BB names (-fno-discard-value-names)"
    args = list(f.arguments)
    root = {v:fresh() for v in args}
    cap = {v:fresh() for v in args}
    j = fresh()
    rows = {b:list(b.instructions) for b in blocks}
    order = {x:i for i,x in enumerate(x for b in blocks for x in rows[b])}
    defs = {b:{i for i in rows[b] if str(i.type)!="void"} for b in blocks}
    phis = {b:[i for i in rows[b] if i.opcode=="phi"] for b in blocks}
    def values(ins):
        return {x for x in ins.operands if x in order}
    successors = {b:[x for x in rows[b][-1].operands if x.value_kind.name=="basic_block"] for b in blocks}
    def incoming(phi,b):
        vals = [x for p,x in zip(phi.incoming_blocks,phi.operands,strict=True) if p==b]
        if not vals or any(x!=vals[0] for x in vals): raise ValueError("inconsistent phi edge")
        return vals[0]
    free = {b:set().union(*(values(i) for i in rows[b] if i.opcode!="phi"))-defs[b] for b in blocks}
    live = {b:set(free[b]) for b in blocks}
    while True:
        old = {b:set(s) for b,s in live.items()}
        for b in blocks:
            for succ in successors[b]:
                used = {incoming(p,b) for p in phis[succ]}
                live[b] |= (old[succ] | (used & order.keys())) - defs[b]
        if old==live: break
    formal = {b:phis[b]+sorted(live[b],key=order.get) for b in blocks}
    params = {b:{x:fresh() for x in formal[b]} for b in blocks}
    def bind(v,x): return c("Bind",x,typ(v.type))
    def field(b):
        env = cap | params[b]
        site = itertools.count()
        def atom(v):
            if v in env: return c("Var",env[v])
            if v.value_kind.name=="constant_int":
                return c("BitLit",str(v.type)[1:],str(v.get_constant_value()))
            raise ValueError(f"unbound or unsupported operand {v}")
        def app(t,aa): return c("App",c("SiteNo",str(next(site))),t,ls(aa))
        def edge(dst):
            aa = [atom(incoming(x,b) if x in phis[dst] else x) for x in formal[dst]]
            return c("Tail",app(c("FieldAt",c("Var",j),label(dst)),aa))
        stmts=[]
        for i in rows[b][:-1]:
            op=i.opcode; a=list(i.operands); s=str(i).strip().split(" = ")[-1]
            if op=="phi": continue
            if op=="call":
                fn=module.get_function(a[-1].name)
                rhs=c("Apply",app(c("FunctionAt",c("Addr",symbol(unit,fn))),map(atom,a[:-1])))
            else:
                if op in ("load","store"):
                    m=re.fullmatch(r"(load|store) (volatile )?(ptr|i32)[ ,][^!]+, align ([0-9]+)",s)
                    if not m: raise ValueError(s)
                    desc=":".join([op,"volatile" if m[2] else "plain",m[3],m[4]])
                elif op=="getelementptr":
                    m=re.fullmatch(r"getelementptr inbounds(?: nuw)? %struct\.(\w+), ptr [^,]+, i32 0, i32 (\d+)",s)
                    if not m: raise ValueError(s)
                    desc="gep:"+m[1]+":"+m[2]; a=a[:1]
                elif op=="icmp" and s.split()[1] in ("eq","ne","ugt"):
                    desc="icmp:"+s.split()[1]
                elif re.match(r"^(?:or|and|add|sub)(?: nsw)? i32 ",s):
                    desc=s.split(" i32 ")[0]
                else: raise ValueError("unsupported instruction: "+s)
                rhs=c("Prim",json.dumps(desc),ls(map(atom,a)))
            if str(i.type)=="void": stmts.append(c("Do",rhs))
            else:
                v=fresh(); stmts.append(c("Let",bind(i,v),rhs)); env[i]=v
        term=rows[b][-1]; a=list(term.operands)
        if term.opcode=="ret": end=c("Ret",c("Just",atom(a[0])) if a else "Nothing")
        elif term.opcode=="br" and len(a)==1: end=edge(a[0])
        elif term.opcode=="br" and len(a)==3: end=c("If",atom(a[0]),edge(a[2]),edge(a[1]))
        else: raise ValueError(str(term))
        return c("Field",ls(bind(x,params[b][x]) for x in formal[b]),ty,c("Block",ls(stmts),end))
    assert not formal[blocks[0]]
    capture=pairs((cap[v],"("+typ(v.type)+","+c("Var",root[v])+")") for v in args)
    group=c("Group",j,c("Header",capture,"M.empty"),pairs((label(b),field(b)) for b in blocks))
    entry=c("Tail",c("App",c("SiteNo","0"),c("FieldAt",c("Var",j),label(blocks[0])),"[]"))
    return c("Function",symbol(unit,f),ls(bind(v,root[v]) for v in args),ty,c("Block",ls([c("Define",group)]),entry))


def main():
    p=argparse.ArgumentParser(description=__doc__); p.add_argument("--out",type=Path,required=True)
    p.add_argument("units",nargs="+",metavar="MODULE=BITCODE"); a=p.parse_args()
    out=[]; names=set(); supply=itertools.count()
    for item in a.units:
        unit,path=item.split("=",1)
        if unit in names: raise ValueError("duplicate unit "+unit)
        names.add(unit)
        module=llvm.parse_bitcode(Path(path).read_bytes()); module.verify()
        for f in module.functions:
            if not f.is_declaration:
                out.append(lower(unit,f,module,supply)); print(unit,f.name,len(list(f.blocks)),"fields")
    a.out.write_text("module Imported where\nimport LocalANF\nimport qualified Data.Map.Strict as M\n"
                     "functions :: [Function String]\nfunctions = [\n  "+",\n  ".join(out)+"\n ]\n",encoding="utf-8")


if __name__=="__main__": main()
