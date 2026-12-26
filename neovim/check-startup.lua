vim.api.nvim_create_autocmd("VimEnter", {
  once = true,
  callback = function()
    vim.api.nvim_exec_autocmds("UIEnter", { modeline = false })
    vim.defer_fn(function()
      if not vim.g.did_very_lazy then
        io.stderr:write("\nFAIL VeryLazy did not run\n")
        vim.cmd("cquit 1")
      elseif vim.v.errmsg ~= "" then
        io.stderr:write("\nFAIL startup showed the errors above\n")
        vim.cmd("cquit 1")
      end
      vim.cmd.edit(vim.uv.cwd())
      if vim.fn.maparg("g?", "n", false, true).desc ~= "netrw Help" then
        io.stderr:write(("\nFAIL netrw mappings did not load: %s\n"):format(vim.v.errmsg))
        vim.cmd("cquit 1")
      end
      vim.cmd("qall!")
    end, 500)
  end,
})
