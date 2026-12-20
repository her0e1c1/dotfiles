local dirs = require("custom.dir_pickers")

-- Snacks is available when the action runs, after lazy.nvim loads the plugin spec.
local function pick(source, opts)
  return function()
    Snacks.dashboard.pick(source, opts)
  end
end

return {
  preset = {
    header = [[
   ███████╗███╗   ██╗ █████╗  ██████╗██╗  ██╗███████╗
   ██╔════╝████╗  ██║██╔══██╗██╔════╝██║ ██╔╝██╔════╝
   ███████╗██╔██╗ ██║███████║██║     █████╔╝ ███████╗
   ╚════██║██║╚██╗██║██╔══██║██║     ██╔═██╗ ╚════██║
   ███████║██║ ╚████║██║  ██║╚██████╗██║  ██╗███████║
   ╚══════╝╚═╝  ╚═══╝╚═╝  ╚═╝ ╚═════╝╚═╝  ╚═╝╚══════╝
          ]],
    ---@type snacks.dashboard.Item[]
    keys = {
      { icon = " ", key = "f", desc = "Find File", action = pick("files") },
      { icon = " ", key = "g", desc = "Find Text", action = pick("live_grep") },
      {
        icon = " ",
        key = "d",
        desc = "Subdirectories (cwd)",
        action = function()
          dirs.subdirectories({ dir = dirs.cwd(), max_depth = 3 })
        end,
      },
      { icon = " ", key = "r", desc = "Recent Files", action = pick("oldfiles") },
      { icon = " ", key = "c", desc = "Config", action = pick("files", { cwd = vim.fn.stdpath("config") }) },
      {
        icon = " ",
        key = "?",
        desc = "Keymaps",
        action = function()
          Snacks.picker.keymaps()
        end,
      },
      { icon = " ", key = "s", desc = "Restore Session", section = "session" },
      {
        icon = " ",
        key = "o",
        desc = "Open netrw (cwd)",
        action = function()
          vim.cmd.edit(dirs.cwd())
        end,
      },
      { icon = " ", key = "O", desc = "netrw History", action = dirs.netrw_history },
      {
        icon = " ",
        key = "l",
        desc = "Files (cwd)",
        action = function()
          dirs.entries(dirs.cwd())
        end,
      },
      { icon = " ", key = "q", desc = "Quit", action = ":qa" },
    },
  },
  sections = {
    { section = "header" },
    { section = "keys", gap = 1, padding = 1 },
    { pane = 2, icon = " ", title = "Recent Files", section = "recent_files", limit = 8, indent = 2, padding = 1 },
    { pane = 2, icon = " ", title = "Projects", section = "projects", indent = 2, padding = 1 },
    { section = "startup" },
  },
}
