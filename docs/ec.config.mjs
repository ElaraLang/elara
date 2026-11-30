import { pluginCollapsibleSections } from '@expressive-code/plugin-collapsible-sections';
import { defineEcConfig } from '@astrojs/starlight/expressive-code';
import elaraGrammar from '../editors/textmate/grammar.ts';

export default defineEcConfig({
  plugins: [pluginCollapsibleSections()],
  shiki: { langs: [elaraGrammar], langAlias: { d2: 'txt' } },
});
