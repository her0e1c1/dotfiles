-- Require every Lua module in the repo's neovim/nvim/lua from inside the container started by home/.local/bin/nvim.
-- A module that exists in the repo but is not mounted, or fails to load, exits non-zero.
-- Run with the repository root as the working directory.
local lua_dir = vim.fs.joinpath(vim.uv.cwd(), "neovim", "nvim", "lua")
local failed = false

for _, file in ipairs(vim.fn.glob(lua_dir .. "/**/*.lua", false, true)) do
  local module = file:sub(#lua_dir + 2, -5):gsub("/", ".")
  local ok, err = pcall(require, module)
  if not ok then
    failed = true
    io.stderr:write(("FAIL %s: %s\n"):format(module, err))
  end
end

os.exit(failed and 1 or 0)
