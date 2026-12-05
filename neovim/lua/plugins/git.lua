-- LazyVim shows git changes one hunk or one commit at a time. diffview.nvim lists every changed
-- file of a diff or of a file's history beside a side-by-side view.
local close = { "n", "q", "<cmd>DiffviewClose<cr>", { desc = "Close Diffview" } }

return {
  {
    "sindrets/diffview.nvim",
    cmd = { "DiffviewOpen", "DiffviewFileHistory" },
    keys = {
      { "<leader>gv", "<cmd>DiffviewOpen<cr>", desc = "Diffview Working Tree" },
      -- --imply-local shows the working tree files on the right, so they stay editable.
      { "<leader>gV", "<cmd>DiffviewOpen origin/HEAD...HEAD --imply-local<cr>", desc = "Diffview Branch" },
      { "<leader>gF", "<cmd>DiffviewFileHistory %<cr>", desc = "Diffview File History" },
    },
    opts = {
      keymaps = {
        view = { close },
        file_panel = { close },
        file_history_panel = { close },
      },
    },
  },
}
