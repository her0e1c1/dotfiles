return {
  {
    "folke/noice.nvim",
    opts = {
      messages = {
        enabled = false,
      },
      notify = {
        enabled = false,
      },
    },
  },
  {
    "miikanissi/modus-themes.nvim",
    lazy = true,
    opts = {
      on_colors = function(colors)
        colors.bg_popup = colors.bg_main
        colors.bg_sidebar = colors.bg_main
      end,
      on_highlights = function(highlights)
        highlights["@punctuation.special.markdown"] = { fg = "#FF9E64", bold = true }
      end,
    },
  },
  { "LazyVim/LazyVim", opts = { colorscheme = "modus_vivendi" } },
}
