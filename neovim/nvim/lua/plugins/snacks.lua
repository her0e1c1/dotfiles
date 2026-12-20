local dirs = require("custom.dir_pickers")

local function buffer_lines()
  Snacks.picker.lines({
    pattern = function(picker)
      -- The picker input holds one line, so use only the first line of a multi-line selection.
      return vim.split(picker:word(), "\n")[1]
    end,
    layout = "default",
    on_show = function(picker)
      -- Keep the current line and scroll position when opening the picker.
      local view = vim.api.nvim_win_call(picker.main, vim.fn.winsaveview)
      picker.list:view(view.lnum, view.topline)
      picker:show_preview()
      picker.layout:maximize()
    end,
  })
end

local function explorer(dir)
  Snacks.explorer({
    cwd = dir,
    layout = { preset = "sidebar", fullscreen = false },
    -- Go up a directory with `p` (replacing paste) instead of `<BS>`.
    win = { list = { keys = { ["<BS>"] = false, p = "explorer_up" } } },
  })
end

local function render_markdown()
  -- Feed the file on stdin. `glow --tui <file>` never stores the body, so a resize re-renders an empty page.
  Snacks.terminal.open(
    "glow --tui <" .. vim.fn.shellescape(vim.api.nvim_buf_get_name(0)),
    -- 0 means the full editor size. Drop the border so it fits on screen.
    { win = { width = 0, height = 0, border = "none" } }
  )
end

local keys = {
  { "<leader>sb", buffer_lines, mode = { "n", "x" }, desc = "Buffer Lines" },
  { "<leader><space>", "<leader>fF", remap = true, desc = "Find Files (Project Root)" },
  { "<leader>fe", "<leader>e", remap = true, desc = "Explorer (Buffer Dir)" },
  { "<leader>fE", "<leader>E", remap = true, desc = "Explorer (Project Root)" },
  { "<leader>r", "<leader>fr", remap = true, desc = "Recent Files (Buffer Dir)" },
  { "<leader>R", "<leader>fR", remap = true, desc = "Recent Files (Project Root)" },
  { "<leader>fh", dirs.netrw_history, desc = "netrw Directory History" },
  {
    -- LazyVim reserves <leader>d for debugging. Keep the shallow picker on j.
    "<leader>j",
    function()
      dirs.subdirectories({ max_depth = 1 })
    end,
    desc = "Direct Subdirectories (Buffer Dir)",
  },
  {
    "<leader>J",
    function()
      dirs.subdirectories({ dir = LazyVim.root() })
    end,
    desc = "Recursive Subdirectories (Project Root)",
  },
  {
    "<leader>f?",
    function()
      Snacks.picker.keymaps()
    end,
    desc = "Find Keymaps",
  },
  {
    "<leader>z",
    function()
      Snacks.zen()
    end,
    desc = "Toggle Zen Mode",
  },
  { "<leader>m", render_markdown, desc = "Render Markdown with glow" },
}

-- Resolve both directories on each keypress so switching buffers also changes the starting point.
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

pair("ff", "fF", "Find Files", function(dir)
  Snacks.picker.files({ cwd = dir })
end)
pair("fg", "fG", "Git Files", function(dir)
  Snacks.picker.git_files({ cwd = dir })
end)
-- LazyVim only binds these keys when lazygit is installed.
if vim.fn.executable("lazygit") == 1 then
  pair("gg", "gG", "Lazygit", function(dir)
    Snacks.lazygit({ cwd = dir })
  end)
end
pair("gl", "gL", "Git Log", function(dir)
  -- Snacks runs git log at the repository root. Limit it by path and keep filtering on commit
  -- messages, since live search would append -S after the path separator.
  Snacks.picker.git_log({ cwd = dir, cmd_args = { "--", dir }, supports_live = false })
end)
pair("fr", "fR", "Recent Files", function(dir)
  Snacks.picker.recent({ cwd = dir, filter = { cwd = true } })
end)
pair("ft", "fT", "Terminal", function(dir)
  Snacks.terminal(nil, { cwd = dir })
end)
pair("e", "E", "Explorer", explorer)
pair("l", "L", "Directory Entries", dirs.entries)
pair("o", "O", "Open netrw", function(dir)
  vim.cmd.edit(dir)
end)
pair("sg", "sG", "Grep", function(dir)
  Snacks.picker.grep({ cwd = dir })
end)
pair("sw", "sW", "Grep Word or Selection", function(dir)
  Snacks.picker.grep_word({ cwd = dir })
end, { "n", "x" })

return {
  "folke/snacks.nvim",
  keys = keys,
  opts = {
    -- Disable top-right notifications so movement stays in the buffer.
    notifier = { enabled = false },
    dashboard = require("custom.dashboard"),
    explorer = {
      enabled = false,
      -- Keep directory buffers on netrw so :edit <dir> follows the netrw workflow.
      replace_netrw = false,
    },
    zen = {
      toggles = { indent = false },
      win = { width = 0 },
    },
    picker = {
      layout = { fullscreen = true },
      sources = {
        explorer = { jump = { close = true }, hidden = true, ignored = false },
        files = { hidden = true },
        grep = { hidden = true },
      },
    },
  },
}
