import re,sys,pathlib
candidate=pathlib.Path(sys.argv[1])
paths=[pathlib.Path('apps/oxlint/src-js/generated/deserialize.js')]
paths.extend(p.relative_to(candidate) for p in sorted((candidate/'napi/parser/src-js/generated/deserialize').glob('*.js')))
assert len(paths)==9
for p in paths:
 old=(pathlib.Path('pristine')/p).read_text()
 new=(candidate/p).read_text()
 name='deserializeIdentifierName'
 func=re.search('function '+name+r'\(pos\) \{.*?\n\}',new,re.S).group(0)
 aliases=['deserializeIdentifierReference','deserializeBindingIdentifier','deserializeLabelIdentifier']
 shared='const '+',\n  '.join(f'{alias} = {name}' for alias in aliases)+';'
 expanded='\n\n'.join(func.replace(name+'(pos)',alias+'(pos)') for alias in aliases)
 assert shared in new and new.replace(shared,expanded)==old,p
 print(p,'verified three aliases, saved bytes',len(old.encode())-len(new.encode()))
