local dirs = require("custom.dir_pickers")

return {
  {
    "folke/snacks.nvim",
    keys = {
      {
        "/",
        function()
          Snacks.picker.lines({
            pattern = vim.fn.expand("<cword>"),
            layout = "default",
            on_show = function(picker)
              local cursor = vim.api.nvim_win_get_cursor(picker.main)
              local info = vim.api.nvim_win_call(picker.main, vim.fn.winsaveview)
              picker.list:view(cursor[1], info.topline)
              picker:show_preview()
              picker.layout:maximize()
            end,
          })
        end,
        mode = { "n", "v" },
        desc = "Buffer Lines",
      },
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
      {
        "<leader>fF",
        "<leader><space>",
        remap = true,
        desc = "Find Files (Project Root)",
      },
      {
        "<leader>E",
        function()
          Snacks.explorer({
            cwd = dirs.buffer_dir(),
            layout = { preset = "sidebar", fullscreen = false },
            -- Go up a directory with `p` (replacing paste) instead of `<BS>`.
            win = { list = { keys = { ["<BS>"] = false, ["p"] = "explorer_up" } } },
          })
        end,
        desc = "Explorer (Current Dir)",
      },
      {
        "<leader>l",
        dirs.entries,
        desc = "Pick Buffer Dir Entries",
      },
      {
        "<leader>d",
        function()
          dirs.subdirectories({ max_depth = 1 })
        end,
        desc = "Pick Recursive Subdirectories",
      },
      {
        "<leader>D",
        function()
          dirs.subdirectories({ dir = LazyVim.root() })
        end,
        desc = "Pick Root Recursive Subdirectories",
      },
      {
        "<leader>L",
        "<leader>fb",
        remap = true,
        desc = "Pick Buffers",
      },
      {
        "<leader>o",
        function()
          vim.cmd.edit(dirs.buffer_dir())
        end,
        desc = "Open Current Directory",
      },
      {
        "<leader>O",
        dirs.netrw_history,
        desc = "Pick netrw Directory History",
      },
      {
        "<leader>r",
        "<leader>fr",
        remap = true,
        desc = "Recent Files",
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
      {
        "<leader>m",
        function()
          -- Feed the file on stdin. `glow --tui <file>` never stores the body, so a resize re-renders an empty page.
          Snacks.terminal.open(
            "glow --tui <" .. vim.fn.shellescape(vim.api.nvim_buf_get_name(0)),
            -- 0 means the full editor size. Drop the border so it fits on screen.
            { win = { width = 0, height = 0, border = "none" } }
          )
        end,
        desc = "Render Markdown with glow",
      },
    },
    opts = {
      -- Disable top-right notifications so movement stays in the buffer.
      notifier = {
        enabled = false,
      },
      dashboard = {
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
            {
              icon = " ",
              key = "f",
              desc = "Find File",
              action = function()
                Snacks.dashboard.pick("files")
              end,
            },
            {
              icon = " ",
              key = "g",
              desc = "Find Text",
              action = function()
                Snacks.dashboard.pick("live_grep")
              end,
            },
            {
              icon = " ",
              key = "d",
              desc = "Subdirectories (cwd)",
              action = function()
                dirs.subdirectories({ dir = dirs.cwd(), max_depth = 3 })
              end,
            },
            {
              icon = " ",
              key = "r",
              desc = "Recent Files",
              action = function()
                Snacks.dashboard.pick("oldfiles")
              end,
            },
            {
              icon = " ",
              key = "c",
              desc = "Config",
              action = function()
                Snacks.dashboard.pick("files", { cwd = vim.fn.stdpath("config") })
              end,
            },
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
            {
              icon = " ",
              key = "O",
              desc = "netrw History",
              action = dirs.netrw_history,
            },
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
          {
            pane = 2,
            icon = " ",
            title = "Recent Files",
            section = "recent_files",
            limit = 8,
            indent = 2,
            padding = 1,
          },
          { pane = 2, icon = " ", title = "Projects", section = "projects", indent = 2, padding = 1 },
          { section = "startup" },
        },
      },
      explorer = {
        enabled = false,
        -- Keep directory buffers on netrw so :edit <dir> follows the netrw workflow.
        replace_netrw = false,
      },
      zen = {
        toggles = {
          indent = false,
        },
        win = {
          width = 0,
        },
      },
      picker = {
        layout = {
          fullscreen = true,
        },
        sources = {
          explorer = {
            jump = { close = true },
            hidden = true,
            ignored = false,
          },
          files = {
            hidden = true,
            exclude = { "**/__pycache__/**", "*.pyc", "*.pyo" },
          },
          grep = {
            hidden = true,
            args = { "--glob", "!__pycache__/**", "--glob", "!*.pyc", "--glob", "!*.pyo" },
          },
        },
      },
    },
  },
}
