local dirs = require("custom.dir_pickers")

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
      { icon = " ", key = "f", desc = "Find File (cwd)", action = "<leader>ff" },
      { icon = " ", key = "g", desc = "Find Text (cwd)", action = "<leader>sg" },
      {
        icon = " ",
        key = "d",
        desc = "Subdirectories (cwd)",
        action = function()
          dirs.subdirectories({ dir = dirs.cwd(), max_depth = 3 })
        end,
      },
      { icon = " ", key = "r", desc = "Recent Files (cwd)", action = "<leader>fr" },
      { icon = " ", key = "c", desc = "Config", action = "<leader>fc" },
      { icon = " ", key = "?", desc = "Keymaps", action = "<leader>f?" },
      { icon = " ", key = "s", desc = "Restore Session", section = "session" },
      { icon = " ", key = "o", desc = "Open netrw (cwd)", action = "<leader>o" },
      { icon = " ", key = "O", desc = "Open netrw (root)", action = "<leader>O" },
      { icon = " ", key = "h", desc = "netrw History", action = "<leader>fh" },
      { icon = " ", key = "l", desc = "Directory Entries (cwd)", action = "<leader>l" },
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
