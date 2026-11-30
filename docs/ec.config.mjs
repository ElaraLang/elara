import { pluginCollapsibleSections } from '@expressive-code/plugin-collapsible-sections';
import { defineEcConfig } from '@astrojs/starlight/expressive-code';
import { pluginCodeblocks } from 'starlight-codeblocks/expressive-code';
import elaraGrammar from '../editors/textmate/grammar.ts';

export default defineEcConfig({
  plugins: [pluginCollapsibleSections(), pluginCodeblocks()],
  shiki: { langs: [elaraGrammar], langAlias: { d2: 'txt' } },
  styleOverrides: {
    collapsibleSections: {
      closedBackgroundColor: 'var(--sl-color-accent-low)',
      closedBorderColor: 'transparent',
      closedTextColor: 'var(--sl-color-gray-2)',
    },
  },
});
