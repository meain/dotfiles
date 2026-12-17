local apps = {}

apps.emacs = "org.gnu.Emacs"
apps.firefox = "org.mozilla.firefox"
apps.safari = "com.apple.Safari"
apps.teams = "com.microsoft.teams2"
apps.slack = "com.tinyspeck.slackmacgap"
apps.chrome = "com.google.Chrome"
apps.obsidian = "md.obsidian"
apps.cursor = "com.todesktop.230313mzl4w4u92"
apps.vscodium = "com.vscodium" -- used for sourcegraph cody
apps.vscode = "com.microsoft.VSCode"
apps.mail = "com.apple.mail"
apps.zed = "dev.zed.Zed"
apps.cal = "com.apple.iCal"
apps.kitty = "net.kovidgoyal.kitty"
apps.dashy = "dev.meain.dashy"
apps.gloss = "dev.meain.gloss"
apps.claude = "com.anthropic.claudefordesktop"
apps.monocode = "com.monocode.desktop"

-- role assignments
apps.browser = apps.firefox
apps.notesApp = apps.obsidian
apps.editor = apps.zed

return apps
