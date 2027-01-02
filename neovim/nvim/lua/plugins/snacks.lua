local dirs = require("custom.dir_pickers")

local function buffer_lines()
  Snacks.picker.lines({
    pattern = function(picker)
      return vim.split(picker:word(), "\n")[1]
    end,
    layout = "default",
    on_show = function(picker)
      local view = vim.api.nvim_win_call(picker.main, vim.fn.winsaveview)
      picker.list:view(view.lnum, view.topline)
      picker:show_preview()
      picker.layout:maximize()
    end,
  })
end

local function render_markdown()
  Snacks.terminal.open(
    "glow --tui <" .. vim.fn.shellescape(vim.api.nvim_buf_get_name(0)),
    { win = { width = 0, height = 0, border = "none" } }
  )
end

local keys = {
  -- CHEATS: Pick a line in the buffer from the cursor word or selection
  { "<leader>sb", buffer_lines, mode = { "n", "x" }, desc = "Buffer Lines" },
  -- CHEATS: Find files from the project root
  { "<leader><space>", "<leader>fF", remap = true, desc = "Find Files (Project Root)" },
  -- CHEATS: Open the explorer in the buffer directory
  { "<leader>fe", "<leader>e", remap = true, desc = "Explorer (Buffer Dir)" },
  -- CHEATS: Open the explorer in the project root
  { "<leader>fE", "<leader>E", remap = true, desc = "Explorer (Project Root)" },
  -- CHEATS: Pick recent files in the buffer directory
  { "<leader>r", "<leader>fr", remap = true, desc = "Recent Files (Buffer Dir)" },
  -- CHEATS: Pick recent files in the project root
  { "<leader>R", "<leader>fR", remap = true, desc = "Recent Files (Project Root)" },
  -- CHEATS: Open netrw in the buffer directory instead of a new line
  { "o", "<leader>o", remap = true, desc = "Open netrw (Buffer Dir)" },
  -- CHEATS: Pick from netrw directory history
  { "<leader>fh", dirs.netrw_history, desc = "netrw Directory History" },
  {
    -- CHEATS: Pick a direct subdirectory of the buffer directory
    "<leader>j",
    function()
      dirs.subdirectories(dirs.buffer_dir(), 1)
    end,
    desc = "Direct Subdirectories (Buffer Dir)",
  },
  {
    -- CHEATS: Pick any subdirectory of the project root
    "<leader>J",
    function()
      dirs.subdirectories(LazyVim.root())
    end,
    desc = "Recursive Subdirectories (Project Root)",
  },
  {
    -- CHEATS: Search keymaps
    "<leader>f?",
    function()
      Snacks.picker.keymaps()
    end,
    desc = "Find Keymaps",
  },
  {
    -- CHEATS: Toggle zen mode
    "<leader>z",
    function()
      Snacks.zen()
    end,
    desc = "Toggle Zen Mode",
  },
  -- CHEATS: Render Markdown in glow
  { "<leader>m", render_markdown, desc = "Render Markdown with glow" },
  -- CHEATS: Restart Neovim to apply edited config
  { "<leader>qr", "<cmd>restart<cr>", desc = "Restart Neovim" },
}

local function pair(lower, upper, desc, action, mode)
  keys[#keys + 1] = {
    "<leader>" .. lower,
    function()
      action(dirs.buffer_dir())
    end,
    mode = mode,
    desc = desc .. " (Buffer Dir)",
  }
  keys[#keys + 1] = {
    "<leader>" .. upper,
    function()
      action(LazyVim.root())
    end,
    mode = mode,
    desc = desc .. " (Project Root)",
  }
end

-- CHEATS: Find files in the buffer directory / project root
pair("ff", "fF", "Find Files", function(dir)
  Snacks.picker.files({ cwd = dir })
end)
-- CHEATS: Find Git files in the buffer directory / project root
pair("fg", "fG", "Git Files", function(dir)
  Snacks.picker.git_files({ cwd = dir })
end)
-- CHEATS: Browse Git commits for the buffer directory / project root
pair("gl", "gL", "Git Log", function(dir)
  Snacks.picker.git_log({ cwd = dir, cmd_args = { "--", dir }, supports_live = false })
end)
-- CHEATS: Pick recent files in the buffer directory / project root
pair("fr", "fR", "Recent Files", function(dir)
  Snacks.picker.recent({ cwd = dir, filter = { cwd = true } })
end)
-- CHEATS: Open a terminal in the buffer directory / project root
pair("ft", "fT", "Terminal", function(dir)
  Snacks.terminal(nil, { cwd = dir })
end)
-- CHEATS: Open the explorer in the buffer directory / project root
pair("e", "E", "Explorer", function(dir)
  Snacks.explorer({ cwd = dir })
end)
-- CHEATS: List entries in the buffer directory / project root
pair("l", "L", "Directory Entries", dirs.entries)
-- CHEATS: Open netrw in the buffer directory / project root
pair("o", "O", "Open netrw", function(dir)
  vim.cmd.edit(dir)
end)
-- CHEATS: Grep in the buffer directory / project root
pair("sg", "sG", "Grep", function(dir)
  Snacks.picker.grep({ cwd = dir })
end)
-- CHEATS: Grep the cursor word or selection in the buffer directory / project root
pair("sw", "sW", "Grep Word or Selection", function(dir)
  Snacks.picker.grep_word({ cwd = dir })
end, { "n", "x" })

return {
  "folke/snacks.nvim",
  keys = keys,
  opts = {
    notifier = { enabled = false },
    dashboard = require("custom.dashboard"),
    explorer = { enabled = false },
    zen = {
      toggles = { indent = false },
      win = { width = 0 },
    },
    picker = {
      layout = { fullscreen = true },
      sources = {
        explorer = {
          hidden = true,
          jump = { close = false },
          layout = { fullscreen = false },
          win = {
            input = { focusable = false },
            list = { keys = { ["<BS>"] = false, p = "explorer_up" } },
          },
        },
        files = { hidden = true },
        grep = { hidden = true },
      },
    },
  },
}
