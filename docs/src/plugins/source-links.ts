import { existsSync } from 'node:fs';
import { relative } from 'node:path';
import { fileURLToPath } from 'node:url';
import { defineMdastPlugin, type MdastPluginEntry } from 'satteri';

const repoRoot = new URL('../../../', import.meta.url);
const contentDir = fileURLToPath(new URL('../content/docs/', import.meta.url));

/**
 * Sets up a MDAST plugin that replaces any links of the form `src:path/to/File#L10`
 * with a link to the file on GitHub at some `ref` (usually the current commit from Github Actions `GITHUB_SHA`),
 * or fails the build if the file doesn't exist locally (we don't wanna get ratelimited from GitHub)
 *
 * @param repo The GitHub repository
 * @param ref The commit or branch that the links should point to
 */
export default function sourceLinks(repo: string, ref: string): MdastPluginEntry {
  const srcUrl = (target: string, page: string): string => {
    const [path = '', hash] = target.split('#', 2);
    if (!existsSync(new URL(path, repoRoot))) {
      throw new Error(`${page}: src:${target} does not exist in the repository`);
    }
    return `https://github.com/${repo}/blob/${ref}/${path}${hash ? `#${hash}` : ''}`;
  };

  return (ctx) => {
    if (!ctx.fileURL) return undefined;
    const page = relative(contentDir, fileURLToPath(ctx.fileURL));
    return defineMdastPlugin({
      name: 'source-links',
      link: (node) => (node.url.startsWith('src:') ? { ...node, url: srcUrl(node.url.slice(4), page) } : undefined),
    });
  };
}
