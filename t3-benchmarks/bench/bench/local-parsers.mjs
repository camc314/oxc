export const names = ['acorn', '@babel/parser', '@swc/core', '@swc-next/parser', 'yuku', 'oxc-parser', 'oxc-parser (raw transfer)'];

export async function loadParser(name) {
  switch (name) {
    case 'acorn': {
      const { Parser } = await import('acorn');
      const { tsPlugin } = await import('@sveltejs/acorn-typescript');
      const classes = {
        js: Parser, jsx: Parser.extend(tsPlugin({ jsx: true })),
        ts: Parser.extend(tsPlugin()), tsx: Parser.extend(tsPlugin({ jsx: true })),
        dts: Parser.extend(tsPlugin({ dts: true })),
      };
      return ({ text, lang, sourceType }) => classes[lang].parse(text, {
        ecmaVersion: 'latest', sourceType, locations: true,
      });
    }
    case '@babel/parser': {
      const { parse } = await import(name);
      return ({ text, lang, sourceType }) => {
        const plugins = ['decorators'];
        if (lang === 'tsx' || lang === 'jsx') plugins.push('jsx');
        if (lang === 'ts' || lang === 'tsx' || lang === 'dts') plugins.push(['typescript', { dts: lang === 'dts' }]);
        return parse(text, { sourceType, plugins, attachComment: false }).program;
      };
    }
    case '@swc/core': {
      const { parseSync } = await import(name);
      return ({ text, lang, sourceType }) => {
        const syntax = lang === 'js' || lang === 'jsx'
          ? { syntax: 'ecmascript', jsx: lang === 'jsx' }
          : { syntax: 'typescript', tsx: lang === 'tsx', dts: lang === 'dts', decorators: true };
        return parseSync(text, { ...syntax, isModule: sourceType === 'module' ? true : 'commonjs', target: 'esnext' });
      };
    }
    case '@swc-next/parser': {
      const { parseSync } = await import(name);
      return ({ text, lang, sourceType }) => parseSync(text, { lang, sourceType }).program;
    }
    case 'yuku': {
      const { parse } = await import(name);
      return ({ text, lang, sourceType }) => {
        const result = parse(text, { lang, sourceType });
        const error = result.diagnostics.find(diagnostic => diagnostic.severity === 'error');
        if (error) throw new SyntaxError(error.message);
        return result.program;
      };
    }
    case 'oxc-parser':
    case 'oxc-parser (raw transfer)': {
      const { parseSync, rawTransferSupported } = await import(process.env.OXC ?? 'oxc-parser');
      const raw = name.endsWith('(raw transfer)');
      if (raw && !rawTransferSupported()) throw new Error('Oxc raw transfer unavailable');
      return ({ path, text, lang, sourceType }) => {
        const result = parseSync(path, text, { lang, sourceType, experimentalRawTransfer: raw });
        if (result.errors.length) throw new SyntaxError(result.errors[0].message);
        return result.program;
      };
    }
    default: throw new Error('Unknown parser ' + name);
  }
}
