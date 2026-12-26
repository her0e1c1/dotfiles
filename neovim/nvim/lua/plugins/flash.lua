return {
  "folke/flash.nvim",
  opts = { modes = { char = { enabled = false } } },
  keys = {
    { "s", false, mode = { "n", "x", "o" } },
    { "S", false, mode = { "n", "x", "o" } },
    { "R", false, mode = { "x", "o" } },
    { "r", false, mode = "o" },
    {
      -- CHEATS: Jump with Flash
      "<leader>sf",
      function()
        require("flash").jump()
      end,
      mode = { "n", "x", "o" },
      desc = "Flash Jump",
    },
  },
}
