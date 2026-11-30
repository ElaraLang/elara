import { defineEcConfig } from '@astrojs/starlight/expressive-code';
import { pluginCodeblocks } from 'starlight-codeblocks/expressive-code';
import elaraGrammar from '../editors/textmate/grammar.ts';

export default defineEcConfig({
  plugins: [pluginCodeblocks()],
  shiki: { langs: [elaraGrammar], langAlias: { d2: 'txt' } },
});
