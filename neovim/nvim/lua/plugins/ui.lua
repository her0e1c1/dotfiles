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
      on_highlights = function(highlights, colors)
        local marker = { fg = "#FF9E64", bold = true }
        highlights["@punctuation.special.markdown"] = marker
        highlights["@markup.list"] = marker
        highlights["@markup.strong"] = { fg = colors.magenta_cooler, bold = true }
        highlights["@markup.italic"] = { fg = colors.magenta_cooler, italic = true }
        highlights["@markup.quote"] = { fg = colors.fg_alt }
        highlights["@markup.heading.1"] = { fg = colors.blue, bg = colors.bg_blue_nuanced, bold = true }
        highlights["@markup.heading.2"] = { fg = colors.yellow, bg = colors.bg_yellow_nuanced, bold = true }
        highlights.RenderMarkdownQuote = marker
        highlights.RenderMarkdownTableHead = marker
        highlights.RenderMarkdownTableRow = marker
      end,
    },
  },
  {
    "MeanderingProgrammer/render-markdown.nvim",
    ft = "markdown",
    opts = {
      heading = { enabled = false },
      code = { enabled = false },
      bullet = { enabled = false },
      checkbox = { bullet = true, right_pad = 2 },
      dash = { enabled = false },
      link = { enabled = false },
      sign = { enabled = false },
    },
  },
  { "folke/which-key.nvim", opts = { preset = "modern" } },
  { "LazyVim/LazyVim", opts = { colorscheme = "modus_vivendi" } },
}
