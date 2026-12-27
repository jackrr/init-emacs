import { spawn } from "node:child_process"

// opencode V2 plugin, deployed to ~/.config/opencode/plugins/ (auto-discovered;
// symlinked from the nixos-niri home config on Linux, manual on macOS). On
// session idle, notify Emacs the same way the Claude Code hook does: desktop
// notification plus a workspaces-sidebar badge, keyed on the ghostel
// terminal's persp/buffer tags (EMACS_PERSP_NAME/EMACS_BUFFER_ID).
export default {
  id: "idle-notify",
  async setup(ctx) {
    await ctx.session.hook("experimental.idle", async (event) => {
      const persp = process.env.EMACS_PERSP_NAME ?? ""
      const bufferId = process.env.EMACS_BUFFER_ID ?? ""
      const form = `(agent-idle-notify ${JSON.stringify(persp)} ${JSON.stringify(bufferId)} "opencode is idle" "opencode")`
      try {
        spawn("emacsclient", ["--eval", form], { stdio: "ignore", detached: true }).unref()
      } catch {}
    })
  },
}