import type { EngineInterface, Register } from 'claude-code'

const TOOL = 'mcp__emacs__open'

const unquote = (s: string) => s.replace(/^(['"])(.*)\1$/, '$2')

async function openInEmacs($: EngineInterface, raw: string): Promise<{ ok: boolean; text: string }> {
  let path = unquote(raw.trim()) || '.'
  if (path === '~' || path.startsWith('~/')) path = ((await $.env.get('HOME')) ?? '~') + path.slice(1)
  const { exitCode, stdout, stderr } = await $.process.run(['open', '-a', 'Emacs', path])
  if (exitCode !== 0) return { ok: false, text: `Emacs did not open ${path}: ${(stderr || stdout).trim()}` }
  return { ok: true, text: `Opened ${path} in Emacs.` }
}

export const register: Register = on => {
  on('session.start', async ($, e, next) => {
    await $.command.register({
      name: 'emacs',
      description: 'Open a file or directory in Emacs (default: the working directory)',
      argumentHint: '[path]',
      immediate: true,
    })
    await $.tool.register({
      name: 'open',
      description: 'Open a file or directory in the Emacs GUI on the user\'s Mac. Use it when the user asks to open something in Emacs, or when a skill says to open a file in Emacs.',
      inputSchema: {
        type: 'object',
        properties: { path: { type: 'string', description: 'Absolute or working-directory-relative path. Defaults to the working directory.' } },
      },
      isDeferred: false,
    })
    return next(e)
  })

  on('command.run', { command: 'emacs' }, async ($, e) => ({ text: (await openInEmacs($, e.args)).text }))

  on('tool.run', { tool: TOOL }, async ($, e) => {
    const input = e.input as { path?: unknown }
    const { ok, text } = await openInEmacs($, typeof input.path === 'string' ? input.path : '')
    return ok ? { result: text } : { deny: text }
  })
}
