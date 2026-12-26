return {
  { "neovim/nvim-lspconfig", enabled = false },
  { "mason-org/mason-lspconfig.nvim", enabled = false },
  { "mason-org/mason.nvim", enabled = false },
  { "folke/lazydev.nvim", enabled = false },
  -- LazyVim adds lazydev to blink.cmp's sources for Lua files, so drop it with lazydev itself.
  {
    "saghen/blink.cmp",
    opts = function(_, opts)
      opts.sources.per_filetype.lua = nil
    end,
  },
  { "stevearc/conform.nvim", enabled = false },
  { "mfussenegger/nvim-lint", enabled = false },

  { "nvim-treesitter/nvim-treesitter", enabled = false },
  { "nvim-treesitter/nvim-treesitter-textobjects", enabled = false },
  { "windwp/nvim-ts-autotag", enabled = false },
}
