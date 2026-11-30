import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';
import d2 from 'astro-d2';
import starlightLinksValidator from 'starlight-links-validator';

const repo = 'ElaraLang/elara';

export default defineConfig({
  site: 'https://elaralang.org',
  trailingSlash: 'always',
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
      customCss: ['./src/styles/custom.css'],
      plugins: [starlightLinksValidator()],
      sidebar: [
        { label: 'Introduction', slug: 'compiler/introduction' },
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
      ],
    }),
  ],
});
