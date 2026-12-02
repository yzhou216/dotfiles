-- settings shared with Vim, in $XDG_CONFIG_HOME/vim next to the vimrc
local config_home = vim.fs.dirname(vim.fn.stdpath("config"))
vim.cmd.source(vim.fs.joinpath(config_home, "vim", "common.vim"))

vim.opt.mouse = "" -- disable mouse support

-- start terminal emulator in insert mode
vim.api.nvim_create_autocmd("TermOpen", {
  group = vim.api.nvim_create_augroup("config.terminal", {}),
  command = "startinsert",
})

-- build the fzf binary whenever vim.pack installs or updates fzf
vim.api.nvim_create_autocmd("PackChanged", {
  group = vim.api.nvim_create_augroup("config.pack", {}),
  callback = function(ev)
    local data = ev.data
    if data.spec.name == "fzf" and (data.kind == "install" or data.kind == "update") then
      vim.system({ "./install", "--bin" }, { cwd = data.path }):wait()
    end
  end,
})

-- plugins, managed by the built-in vim.pack
local function github(repo)
  return "https://github.com/" .. repo
end

vim.pack.add({
  github("github/copilot.vim"), -- GitHub Copilot
  github("airblade/vim-gitgutter"), -- show git diff in gutter
  github("neovim/nvim-lspconfig"), -- configurations for language servers
  github("junegunn/fzf"), -- fuzzy finder: fzf
  github("junegunn/fzf.vim"),
  github("laurelmay/riscv.vim"), -- RISC-V assembly syntax highlighting
  github("christoomey/vim-tmux-navigator"), -- vim tmux navigator
})

-- improve vim-gitgutter colors, in GUI colors too for 'termguicolors'
vim.api.nvim_set_hl(0, "SignColumn", {})
vim.api.nvim_set_hl(0, "GitGutterAdd", { ctermfg = "green", fg = "Green" })
vim.api.nvim_set_hl(0, "GitGutterChange", { ctermfg = "yellow", fg = "Yellow" })
vim.api.nvim_set_hl(0, "GitGutterDelete", { ctermfg = "red", fg = "Red" })
vim.api.nvim_set_hl(0, "GitGutterChangeDelete", { ctermfg = "yellow", fg = "Yellow" })

-- hunk jumping: gitgutter
vim.keymap.set("n", "<Leader>gj", "<Cmd>GitGutterNextHunk<CR>")
vim.keymap.set("n", "<Leader>gk", "<Cmd>GitGutterPrevHunk<CR>")

-- language servers from the workstation module of the NixOS and nix-darwin
-- flake and from the dev shell of this repository (lua_ls, vimls), with their
-- executables; enable only those on PATH, since vim.lsp.enable() still starts
-- servers whose cmd is a function, like cssls, html, jdtls and jsonls
local servers = {
  bashls = "bash-language-server",
  clangd = "clangd",
  cssls = "vscode-css-language-server",
  gopls = "gopls",
  hls = "haskell-language-server-wrapper",
  html = "vscode-html-language-server",
  jdtls = "jdtls",
  jsonls = "vscode-json-language-server",
  lua_ls = "lua-language-server",
  marksman = "marksman",
  nil_ls = "nil",
  pylyzer = "pylyzer",
  rust_analyzer = "rust-analyzer",
  sqls = "sqls",
  texlab = "texlab",
  vimls = "vim-language-server",
}

vim.lsp.enable(vim.iter(servers)
  :filter(function(_, executable)
    return vim.fn.executable(executable) == 1
  end)
  :map(function(name)
    return name
  end)
  :totable())

-- show diagnostics at the end of the line, as before Neovim 0.11
vim.diagnostic.config({ virtual_text = true })

-- go to the definition with gd, as lsp-zero mapped it, and complete
-- automatically in buffers with a language server
vim.api.nvim_create_autocmd("LspAttach", {
  group = vim.api.nvim_create_augroup("config.lsp", {}),
  callback = function(ev)
    local client = assert(vim.lsp.get_client_by_id(ev.data.client_id))
    if client:supports_method("textDocument/definition") then
      vim.keymap.set("n", "gd", vim.lsp.buf.definition, { buf = ev.buf })
    end
    if client:supports_method("textDocument/completion") then
      vim.bo[ev.buf].completeopt = "menuone,noselect,popup"
      vim.lsp.completion.enable(true, client.id, ev.buf, { autotrigger = true })
    end
  end,
})

-- accept the selected completion item, or the first one if none is
-- selected, with <CR> or <Tab>; otherwise <Tab> still jumps to the next
-- snippet placeholder like the default mapping, and copilot.vim falls back
-- to this <Tab> mapping when it has no suggestion to accept
local accept = [[complete_info(["selected"]).selected == -1 ? "\<C-n>\<C-y>" : "\<C-y>"]]
local jump = [[v:lua.vim.snippet.active(#{direction: 1}) ? "\<Cmd>lua vim.snippet.jump(1)\<CR>"]]
vim.keymap.set("i", "<CR>", "pumvisible() ? " .. accept .. [[ : "\<CR>"]], { expr = true, replace_keycodes = false })
vim.keymap.set("i", "<Tab>", "pumvisible() ? " .. accept .. " : " .. jump .. [[ : "\<Tab>"]], { expr = true, replace_keycodes = false })

-- request completion from language servers
vim.keymap.set("i", "<C-Space>", function()
  vim.lsp.completion.get()
end)

-- disable GitHub Copilot by default on startup
vim.g.copilot_enabled = false

-- fuzzy search files: fzf
vim.keymap.set("n", "<Leader>fs", "<Cmd>Files!<CR>")
