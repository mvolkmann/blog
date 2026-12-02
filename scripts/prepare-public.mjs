import {cpSync, existsSync, mkdirSync, rmSync} from 'node:fs';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

export const publicMappings = [
  ['src/assets', 'public/assets'],
  ['src/js', 'public/js']
];

export function includePublicFile(filename) {
  return !filename.endsWith('.DS_Store');
}

export function preparePublic(rootDir, {clean = true} = {}) {
  mkdirSync(path.join(rootDir, 'public'), {recursive: true});

  for (const [source, target] of publicMappings) {
    const sourcePath = path.join(rootDir, source);
    const targetPath = path.join(rootDir, target);

    if (clean) rmSync(targetPath, {force: true, recursive: true});
    if (!existsSync(sourcePath)) continue;

    cpSync(sourcePath, targetPath, {
      recursive: true,
      filter: includePublicFile
    });
  }
}

if (
  process.argv[1] &&
  import.meta.url === pathToFileURL(process.argv[1]).href
) {
  preparePublic(process.cwd());
}
