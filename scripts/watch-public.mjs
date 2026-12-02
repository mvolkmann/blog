import {cpSync, mkdirSync, rmSync} from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {
  preparePublic,
  publicMappings,
  includePublicFile
} from './prepare-public.mjs';

export default function watchPublic() {
  let rootDir;

  return {
    name: 'watch-public',
    hooks: {
      'astro:config:setup': ({command, config}) => {
        if (command !== 'dev') return;
        rootDir = fileURLToPath(config.root);
        preparePublic(rootDir, {clean: false});
      },
      'astro:server:setup': ({server, logger}) => {
        server.watcher.on('all', (event, filename) => {
          if (event !== 'add' && event !== 'change' && event !== 'unlink')
            return;
          if (!includePublicFile(filename)) return;

          const source = path.resolve(rootDir, filename);
          for (const [sourceDir, targetDir] of publicMappings) {
            const relative = path.relative(
              path.join(rootDir, sourceDir),
              source
            );
            if (
              !relative ||
              relative === '..' ||
              relative.startsWith('..' + path.sep)
            )
              continue;

            const target = path.join(rootDir, targetDir, relative);
            try {
              if (event === 'unlink') {
                rmSync(target, {force: true});
              } else {
                mkdirSync(path.dirname(target), {recursive: true});
                cpSync(source, target);
              }
            } catch (error) {
              logger.error(`Could not sync ${filename}: ${error.message}`);
            }
          }
        });
      }
    }
  };
}
