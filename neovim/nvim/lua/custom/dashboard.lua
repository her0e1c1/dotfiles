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
      -- CHEATS: Find files
      { icon = " ", key = "f", desc = "Find File (cwd)", action = "<leader>ff" },
      -- CHEATS: Grep
      { icon = " ", key = "g", desc = "Find Text (cwd)", action = "<leader>sg" },
      {
        icon = " ",
        -- CHEATS: Pick a subdirectory up to 3 levels deep
        key = "d",
        desc = "Subdirectories (cwd)",
        action = function()
          dirs.subdirectories({ dir = dirs.cwd(), max_depth = 3 })
        end,
      },
      -- CHEATS: Pick recent files
      { icon = " ", key = "r", desc = "Recent Files (cwd)", action = "<leader>fr" },
      -- CHEATS: Find Neovim config files
      { icon = " ", key = "c", desc = "Config", action = "<leader>fc" },
      -- CHEATS: Search keymaps
      { icon = " ", key = "?", desc = "Keymaps", action = "<leader>f?" },
      -- CHEATS: Restore the session
      { icon = " ", key = "s", desc = "Restore Session", section = "session" },
      -- CHEATS: Open netrw
      { icon = " ", key = "o", desc = "Open netrw (cwd)", action = "<leader>o" },
      -- CHEATS: Open the project root in netrw
      { icon = " ", key = "O", desc = "Open netrw (root)", action = "<leader>O" },
      -- CHEATS: Pick from netrw directory history
      { icon = " ", key = "h", desc = "netrw History", action = "<leader>fh" },
      -- CHEATS: List directory entries
      { icon = " ", key = "l", desc = "Directory Entries (cwd)", action = "<leader>l" },
      -- CHEATS: Quit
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
