"""Differential tests of fp-yaml against PyYAML (YAML 1.1) and jsonpath-rfc9535.

Optional, manual tool: it is not part of fpmake or the unit tests.

  pip install pyyaml jsonpath-rfc9535        (preferably in a virtual environment)
  fpc -Mobjfpc -Sh -Fusrc -FUlib -FElib tests/diff/ourjson.pp
  python tests/diff/diff11.py scalars|merge|path [count] [seed] [--exe path/to/ourjson]

scalars  ypoYAML11Scalars against PyYAML (known, intended differences are listed in the README)
merge    ypoMergeKeys against PyYAML
path     JSONPath against jsonpath-rfc9535 (the Python reference implementation of RFC 9535)

merge and path exit with 1 on any difference; scalars only lists them (some are intended). The same seed gives the same inputs.
"""
import json
import math
import random
import subprocess
import sys
import tempfile
import os

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, '..', '..'))


def find_ours():
    if '--exe' in sys.argv:
        i = sys.argv.index('--exe')
        exe = sys.argv[i + 1]
        del sys.argv[i:i + 2]
        return exe
    name = 'ourjson.exe' if os.name == 'nt' else 'ourjson'
    p = os.path.join(ROOT, 'lib', name)
    if os.path.isfile(p):
        return p
    sys.exit('ourjson not found: build it with\n'
             '  fpc -Mobjfpc -Sh -Fusrc -FUlib -FElib tests/diff/ourjson.pp\n'
             'or pass --exe')


OURS = None   # set in main

try:
    import yaml
except ImportError:
    yaml = None


def ours(text, *flags, query=None):
    with tempfile.NamedTemporaryFile('w', suffix='.yaml', delete=False, encoding='utf-8', newline='\n') as f:
        f.write(text)
        name = f.name
    qname = None
    if query is not None:
        with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False, encoding="utf-8", newline="") as qf:
            qf.write(query)
            qname = qf.name
        flags = (*flags, "-Q", qname)
    try:
        out = subprocess.run([OURS, *flags, name], capture_output=True, encoding='utf-8').stdout
    finally:
        os.unlink(name)
        if qname:
            os.unlink(qname)
    return out


def norm(v):
    """JSON-comparable form: floats and ints compare as numbers."""
    if isinstance(v, bool) or v is None or isinstance(v, str):
        return v
    if isinstance(v, (int, float)):
        return float(v)
    if isinstance(v, list):
        return [norm(x) for x in v]
    if isinstance(v, dict):
        return {str(k): norm(x) for k, x in v.items()}
    return repr(v)


def kind(v):
    if v is None: return 'null'
    if isinstance(v, bool): return 'bool'
    if isinstance(v, (int, float)): return 'number'
    if isinstance(v, str): return 'string'
    return type(v).__name__


# ------------------------------------------------------------------ scalars

def scalar_corpus(rnd, n):
    words = ['y', 'n', 'yes', 'no', 'on', 'off', 'true', 'false', 'null', '~']
    out = set()
    for w in words:
        out.update({w, w.capitalize(), w.upper()})
    out.update(['yEs', 'nO', 'oFf', 'On', 'oN', 'tRue'])
    digits = '0123456789'
    for _ in range(n):
        form = rnd.choice(['dec', 'us', 'oct', 'bin', 'hex', 'flt', 'flt_us', 'sign', 'junk'])
        sign = rnd.choice(['', '', '-', '+'])
        if form == 'dec':
            s = sign + str(rnd.randint(0, 10**rnd.randint(1, 15)))
        elif form == 'us':
            d = str(rnd.randint(1, 10**9))
            pos = rnd.randint(0, len(d))
            s = sign + d[:pos] + '_' + d[pos:]
        elif form == 'oct':
            s = sign + '0' + ''.join(rnd.choice('01234567_8') for _ in range(rnd.randint(1, 6)))
        elif form == 'bin':
            s = sign + '0b' + ''.join(rnd.choice('01_2') for _ in range(rnd.randint(0, 8)))
        elif form == 'hex':
            s = sign + '0x' + ''.join(rnd.choice('0123456789abcdefABCDEF_g') for _ in range(rnd.randint(0, 6)))
        elif form == 'flt':
            s = sign + str(rnd.randint(0, 999)) + '.' + str(rnd.randint(0, 999))
        elif form == 'flt_us':
            s = sign + str(rnd.randint(1, 99)) + '_' + str(rnd.randint(100, 999)) + '.' + str(rnd.randint(0, 99))
        elif form == 'sign':
            s = sign + rnd.choice(['.5', '5.', '1e3', '1.5e3', '1.5e+3', '1E-2', '.inf', '1_000', '0o17', '1:30', '0'])
        else:
            s = ''.join(rnd.choice(digits + '_.-+xobe') for _ in range(rnd.randint(1, 6)))
        out.add(s)
    return sorted(out)


def run_scalars(n, seed):
    rnd = random.Random(seed)
    corpus = [s for s in scalar_corpus(rnd, n) if s not in ('.inf', '-.inf', '+.inf')]
    ref, keep = [], []
    for s in corpus:
        try:
            ref.append(yaml.safe_load(s + '\n'))
            keep.append(s)
        except (yaml.YAMLError, ValueError):
            pass   # PyYAML itself fails on some, like 0b
    skipped = len(corpus) - len(keep)
    corpus = keep
    text = ''.join('- %s\n' % s for s in corpus)
    got_text = ours(text, '-s')
    try:
        got = json.loads(got_text)
    except ValueError:
        print('ours failed:', got_text[:300])
        return 1
    if len(got) != len(ref):
        print('different lengths', len(got), len(ref))
        return 1
    bad = {}
    for s, r, g in zip(corpus, ref, got):
        same = kind(r) == kind(g)
        if same and kind(r) == 'number':
            same = math.isclose(float(r), float(g), rel_tol=1e-9, abs_tol=1e-12)
        elif same:
            same = (r == g)
        if not same:
            bad.setdefault((kind(r), kind(g)), []).append((s, r, g))
    print("scalars: %d compared (%d skipped, PyYAML fails), %d differ" % (len(corpus), skipped, sum(len(v) for v in bad.values())))
    for (kr, kg), items in sorted(bad.items()):
        print('  PyYAML %s, ours %s: %d' % (kr, kg, len(items)))
        for s, r, g in items[:12]:
            print('     %-14r PyYAML %r ours %r' % (s, r, g))
    return 0


# ------------------------------------------------------------------ merge keys

def gen_merge(rnd):
    names = ['A', 'B', 'C']
    keys = ['a', 'b', 'c', 'd', 'e']
    lines = []
    for nm in names:
        ks = rnd.sample(keys, rnd.randint(0, 4))
        lines.append('%s: &%s {%s}' % (nm.lower(), nm, ', '.join('%s: %s%d' % (k, nm, rnd.randint(0, 9)) for k in ks)))
    lines.append('m:')
    pre = rnd.randint(0, 2)
    entries = []
    for _ in range(pre):
        entries.append('  %s: own%d' % (rnd.choice(keys), rnd.randint(0, 9)))
    how = rnd.choice(['one', 'seq', 'inline', 'seqinline'])
    refs = rnd.sample(names, rnd.randint(1, 3))
    if how == 'one':
        merge = '  <<: *%s' % refs[0]
    elif how == 'seq':
        merge = '  <<: [%s]' % ', '.join('*' + r for r in refs)
    elif how == 'inline':
        merge = '  <<: {x: inl, a: inl}'
    else:
        merge = '  <<: [*%s, {x: inl, a: inl}]' % refs[0]
    pos = rnd.randint(0, len(entries))
    entries.insert(pos, merge)
    for _ in range(rnd.randint(0, 2)):
        entries.append('  %s: late%d' % (rnd.choice(keys), rnd.randint(0, 9)))
    # duplicate explicit keys are invalid YAML: drop repeated ones
    seen, final = set(), []
    for e in entries:
        k = e.strip().split(':')[0]
        if k in seen and k != '<<':
            continue
        seen.add(k)
        final.append(e)
    lines.extend(final)
    return '\n'.join(lines) + '\n'


def run_merge(n, seed):
    rnd = random.Random(seed)
    bad = 0
    for i in range(n):
        text = gen_merge(rnd)
        try:
            ref = norm(yaml.safe_load(text))
        except yaml.YAMLError:
            continue
        got_text = ours(text, '-m')
        try:
            got = norm(json.loads(got_text))
        except ValueError:
            got = got_text
        if ref != got:
            bad += 1
            if bad <= 5:
                print('MISMATCH\n' + text + 'PyYAML: %r\nours:   %r\n' % (ref, got))
    print('merge: %d documents, %d differ' % (n, bad))
    return 1 if bad else 0


# ------------------------------------------------------------------ jsonpath

def run_path(n, seed):
    try:
        import jsonpath_rfc9535 as jp
    except ImportError:
        sys.exit('jsonpath-rfc9535 is needed: pip install jsonpath-rfc9535')
    rnd = random.Random(seed)

    def rdoc(d=0):
        t = rnd.random()
        if d > 3 or t < 0.35:
            return rnd.choice([1, 2, 3, 2.5, 'a', 'b', 'abc', 'x y', True, False, None, 0, -1])
        if t < 0.65:
            return [rdoc(d + 1) for _ in range(rnd.randint(0, 4))]
        return {rnd.choice('abcdef'): rdoc(d + 1) for _ in range(rnd.randint(0, 4))}

    atoms = ['.a', '.b', '.*', '..a', '..*', '[0]', '[1]', '[-1]', '[*]', '[0:2]', '[::-1]', '[1:]', "['a']",
             "['a','b']", '[0,1]', '..[0]', '[?@]', '[?@.a]', '[?@>1]', '[?@==1]', '[?@.a==@.b]', '[?!@.a]',
             "[?@=='a']", '[?count(@.*)>1]', '[?length(@)>1]', "[?match(@,'a.*')]", "[?search(@,'b')]",
             '[?@.a && @.b]', '[?@.a || @>1]', '[?value(@.a)==1]', '[?@<=2 && @>=1]', '..[?@.a]', '[?$.a]']
    bad = checked = nonempty = invalid = 0
    for i in range(n):
        doc = rdoc()
        if not isinstance(doc, (dict, list)):
            doc = [doc]
        q = '$' + ''.join(rnd.choice(atoms) for _ in range(rnd.randint(0, 3)))
        try:
            ref = [n.value for n in jp.find(q, doc)]
        except Exception as e:
            ref = 'INVALID'
        text = json.dumps(doc)
        got_text = ours(text, query=q)
        if got_text.startswith('ERROR'):
            got = 'INVALID'
        else:
            try:
                got = json.loads(got_text)
            except ValueError:
                got = got_text
        checked += 1
        if isinstance(ref, list) and ref:
            nonempty += 1
        if ref == "INVALID":
            invalid += 1
        if json.dumps(ref, sort_keys=True) != json.dumps(got, sort_keys=True) and \
           not (isinstance(ref, list) and isinstance(got, list) and norm(ref) == norm(got)):
            bad += 1
            if bad <= 8:
                print('MISMATCH %s\n  doc  %s\n  ref  %s\n  ours %s' % (q, text, json.dumps(ref), json.dumps(got) if got != 'INVALID' else got))
    print("path: %d queries (%d with results, %d invalid), %d differ" % (checked, nonempty, invalid, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    OURS = find_ours()
    modes = {'scalars': run_scalars, 'merge': run_merge, 'path': run_path}
    if len(sys.argv) < 2 or sys.argv[1] not in modes:
        sys.exit(__doc__)
    what = sys.argv[1]
    if what in ('scalars', 'merge') and yaml is None:
        sys.exit('PyYAML is needed: pip install pyyaml')
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 300
    seed = int(sys.argv[3]) if len(sys.argv) > 3 else 1
    sys.exit(modes[what](count, seed))
