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
        highlights.SnacksIndent = { fg = colors.bg_dim }
        highlights.SnacksIndentScope = { fg = colors.bg_active }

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

        local plain = { fg = colors.fg_main }
        local variable = { fg = "#9CDCFE" }
        local string = { fg = "#CE9178" }
        local operator = { fg = "#D4D4D4" }
        local control = { fg = "#C586C0" }
        local command = { fg = "#DCDCAA" }
        local shell = {
          shShellVariables = variable,
          shSetList = variable,
          shString = string,
          shQuote = string,
          shOperator = operator,
          shTestOpr = operator,
          shCmdSubRegion = operator,
          shArithRegion = operator,
          shConditional = control,
          shLoop = control,
          shSnglCase = control,
          shStatement = command,
          shSet = command,
          shFunctionOne = { fg = "#DCDCAA", bold = true },
          shOption = { fg = "#569CD6" },
          shComment = { fg = "#6A9955" },
          shRepeat = plain,
          shNoQuote = plain,
          shCommandSub = plain,
          shArithmetic = plain,
        }
        for group, highlight in pairs(shell) do
          highlights[group] = highlight
        end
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
