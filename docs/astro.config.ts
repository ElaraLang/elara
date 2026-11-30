import { existsSync, readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { satteri } from '@astrojs/markdown-satteri';
import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';
import d2 from 'astro-d2';
import codeblocks from 'starlight-codeblocks';
import starlightLinksValidator from 'starlight-links-validator';
import sourceLinks from './src/plugins/source-links.ts';

const repo = 'ElaraLang/elara';
const haddockDir = fileURLToPath(new URL('../haddocks/elara', import.meta.url));
if (!existsSync(haddockDir))
  console.warn('No Haddock build found, <Haddock> links cannot be validated. Run `just haddock`.');

// Replace the white with whatever the current colour is so it also works on a light theme
const elaraIcon = readFileSync(new URL('./src/assets/logo-white.svg', import.meta.url), 'utf8').replace(
  'fill:#fff',
  'fill:currentColor',
);

export default defineConfig({
  site: 'https://elaralang.org',
  trailingSlash: 'always',
  vite: { define: { 'import.meta.env.HADDOCK_DIR': JSON.stringify(haddockDir) } },
  markdown: {
    processor: satteri({
      mdastPlugins: [
        // GitHub Actions set GITHUB_SHA, so source links are always permalinks to the commit the docs were built from.
        sourceLinks(repo, process.env.GITHUB_SHA ?? 'main'),
      ],
    }),
  },
  integrations: [
    d2({ experimental: { useD2js: true }, inline: true }),
    starlight({
      title: 'Elara',
      logo: { light: './src/assets/logo-purple.svg', dark: './src/assets/logo-white.svg', alt: '' },
      description: 'Documentation for Elara, a purely functional programming language targeting the JVM.',
      social: [
        { icon: 'github', label: 'GitHub', href: `https://github.com/${repo}` },
        { icon: 'discord', label: 'Discord', href: 'https://discord.gg/xu5gSTV' },
      ],
      editLink: { baseUrl: `https://github.com/${repo}/edit/main/docs/` },
      lastUpdated: true,
      head: [
        {
          tag: 'script',
          attrs: {
            defer: true,
            src: 'https://analytics.developerden.org/script.js',
            'data-website-id': 'e8366f2b-6e8e-4be2-a05c-76d5301f09da',
            'data-domains': 'elaralang.org',
          },
        },
      ],
      customCss: ['./src/styles/custom.css'],
      components: {
        Hero: './src/components/Hero.astro',
      },
      // Haddock gets copied into /haddock/ after the Astro build, so the validator can't see it and would complain
      plugins: [
        codeblocks({
          notation: { comments: { elara: ['--', '/- -/'] } },
          apiLinks: false,
          fileIcons: { files: { '.elr': 'elara' }, icons: { elara: elaraIcon } },
          runnable: { runtimes: { elara: './src/live/runtime.ts' } },
        }),
        starlightLinksValidator({ exclude: ['/haddock/', '/haddock/**'] }),
      ],
      sidebar: [
        { label: 'Introduction', slug: 'compiler/introduction' },
        'examples',
        {
          label: 'Language Reference',
          items: [
            {
              label: 'Syntax',
              items: [
                { label: 'Overview', slug: 'language/syntax' },
                {
                  label: 'Lexical Structure',
                  items: [
                    { label: 'Overview', slug: 'language/syntax/lexical-structure' },
                    'language/syntax/lexical-structure/layout',
                  ],
                },
                'language/syntax/annotations',
                'language/syntax/constant-expressions',
                'language/syntax/comments',
              ],
            },
            'language/modules',
          ],
        },
        {
          label: 'Compiler Usage',
          items: ['compiler/usage/cli'],
        },
        {
          label: 'Compiler Internals',
          items: [
            'compiler/internals/setup',
            {
              label: 'Architecture',
              items: [
                { label: 'Overview', slug: 'compiler/internals/architecture' },
                'compiler/internals/architecture/effects',
                'compiler/internals/architecture/queries',
                'compiler/internals/architecture/errors',
                'compiler/internals/architecture/primitives',
              ],
            },
            {
              label: 'Stages',
              items: [
                { label: 'Overview', slug: 'compiler/internals/stages' },
                'compiler/internals/stages/lexing',
                'compiler/internals/stages/parsing',
                'compiler/internals/stages/desugaring',
                'compiler/internals/stages/renaming',
                'compiler/internals/stages/shunting',
                'compiler/internals/stages/type-inference',
                'compiler/internals/stages/to-core',
                'compiler/internals/stages/core-to-core',
                'compiler/internals/stages/jvm-backend',
              ],
            },
          ],
        },
        {
          label: 'API (Haddock)',
          link: '/haddock/',
          attrs: { target: '_self' },
        },
      ],
    }),
  ],
});
