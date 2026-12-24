-- Start the config in the container that home/.local/bin/nvim runs, load lazy.nvim's VeryLazy
-- plugins, and exit non-zero if startup showed an error, such as a plugin `config` that failed.
-- Headless Neovim prints each error to stderr, so the log names the cause.
-- Run with `nvim --headless -S neovim/check-startup.lua` from the repository root.
vim.api.nvim_create_autocmd("VimEnter", {
  once = true,
  callback = function()
    -- lazy.nvim runs VeryLazy once a UI attaches, which never happens in headless mode.
    vim.api.nvim_exec_autocmds("UIEnter", { modeline = false })
    -- LazyVim holds startup notifications for up to 500 ms before it shows them. Its timer starts
    -- before VimEnter, so they have all been shown when this runs.
    vim.defer_fn(function()
      if not vim.g.did_very_lazy then
        io.stderr:write("\nFAIL VeryLazy did not run\n")
        vim.cmd("cquit 1")
      elseif vim.v.errmsg ~= "" then
        io.stderr:write("\nFAIL startup showed the errors above\n")
        vim.cmd("cquit 1")
      end
      -- after/ftplugin/netrw.lua loads only when netrw opens, and netrw hides its errors.
      -- Check the last mapping, which exists only if the whole file ran.
      vim.cmd.edit(vim.uv.cwd())
      if vim.fn.maparg("g?", "n", false, true).desc ~= "netrw Help" then
        io.stderr:write(("\nFAIL netrw mappings did not load: %s\n"):format(vim.v.errmsg))
        vim.cmd("cquit 1")
      end
      -- blink.cmp requires a filetype's completion sources only when it completes there.
      require("lazy").load({ plugins = { "blink.cmp" } })
      local filetypes = vim.tbl_keys(require("blink.cmp.config").sources.per_filetype)
      for _, filetype in ipairs({ "text", unpack(filetypes) }) do
        vim.cmd.enew()
        vim.bo.filetype = filetype
        local ok, err = pcall(require("blink.cmp.sources.lib").get_enabled_providers, "default")
        if not ok then
          io.stderr:write(("\nFAIL blink.cmp sources for %s did not load: %s\n"):format(filetype, err))
          vim.cmd("cquit 1")
        end
      end
      vim.cmd("qall!")
    end, 500)
  end,
})
