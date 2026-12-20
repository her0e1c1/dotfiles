local dirs = require("custom.dir_pickers")

local function buffer_lines()
  Snacks.picker.lines({
    pattern = vim.fn.expand("<cword>"),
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

local function explorer()
  Snacks.explorer({
    cwd = dirs.buffer_dir(),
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

return {
  "folke/snacks.nvim",
  keys = {
    { "/", buffer_lines, mode = { "n", "v" }, desc = "Buffer Lines" },
    {
      "<leader>ff",
      function()
        Snacks.picker.files({ cwd = dirs.buffer_dir() })
      end,
      desc = "Find Files (Current Dir)",
    },
    {
      "<leader><space>",
      function()
        Snacks.picker.files({ cwd = LazyVim.root() })
      end,
      desc = "Find Files (Project Root)",
    },
    { "<leader>fF", "<leader><space>", remap = true, desc = "Find Files (Project Root)" },
    { "<leader>E", explorer, desc = "Explorer (Current Dir)" },
    { "<leader>l", dirs.entries, desc = "Pick Buffer Dir Entries" },
    {
      -- LazyVim uses <leader>d as its debug and profiler group, so this lives on a free key.
      "<leader>j",
      function()
        dirs.subdirectories({ max_depth = 1 })
      end,
      desc = "Pick Subdirectories (max depth 1)",
    },
    {
      "<leader>D",
      function()
        dirs.subdirectories({ dir = LazyVim.root() })
      end,
      desc = "Pick Root Recursive Subdirectories",
    },
    { "<leader>L", "<leader>fb", remap = true, desc = "Pick Buffers" },
    {
      "<leader>o",
      function()
        vim.cmd.edit(dirs.buffer_dir())
      end,
      desc = "Open Current Directory",
    },
    { "<leader>O", dirs.netrw_history, desc = "Pick netrw Directory History" },
    { "<leader>r", "<leader>fr", remap = true, desc = "Recent Files" },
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
  },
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
