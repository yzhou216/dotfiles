-- settings shared with Vim, in $XDG_CONFIG_HOME/vim next to the vimrc
local config_home = vim.fs.dirname(vim.fn.stdpath("config"))
vim.cmd.source(config_home .. "/vim/common.vim")

vim.opt.mouse = "" -- disable mouse support

-- start terminal emulator in insert mode
vim.api.nvim_create_autocmd("TermOpen", {
  group = vim.api.nvim_create_augroup("config.terminal", {}),
  command = "startinsert",
})

-- the rest needs Neovim 0.12, for vim.pack and 'autocomplete'; an older
-- Neovim, such as that of Debian or Ubuntu, keeps the settings above
if vim.fn.has("nvim-0.12") == 0 then
  return
end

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
  github("airblade/vim-gitgutter"), -- show git diff in gutter
  github("neovim/nvim-lspconfig"), -- configurations for language servers
  github("junegunn/fzf"), -- fuzzy finder: fzf
  github("junegunn/fzf.vim"),
  github("laurelmay/riscv.vim"), -- RISC-V assembly syntax highlighting
  github("christoomey/vim-tmux-navigator"), -- vim tmux navigator
})

-- color the vim-gitgutter signs like the diff groups of the color scheme
vim.api.nvim_set_hl(0, "SignColumn", {})
vim.api.nvim_set_hl(0, "GitGutterAdd", { link = "Added" })
vim.api.nvim_set_hl(0, "GitGutterChange", { link = "Changed" })
vim.api.nvim_set_hl(0, "GitGutterDelete", { link = "Removed" })
vim.api.nvim_set_hl(0, "GitGutterChangeDelete", { link = "Changed" })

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

-- complete while typing, with items from the language server ('omnifunc')
-- first and then a few words from the current and the other buffers
vim.o.autocomplete = true
vim.o.complete = "o,.^5,w^5,b^5,u^5"
vim.o.completeopt = "menuone,noselect,popup"

-- go to the definition with gd and to the declaration with gD, as lsp-zero
-- mapped them, and let the language server expand snippets and apply the
-- edits of accepted items
vim.api.nvim_create_autocmd("LspAttach", {
  group = vim.api.nvim_create_augroup("config.lsp", {}),
  callback = function(ev)
    local client = assert(vim.lsp.get_client_by_id(ev.data.client_id))
    if client:supports_method("textDocument/definition") then
      vim.keymap.set("n", "gd", vim.lsp.buf.definition, { buf = ev.buf })
    end
    if client:supports_method("textDocument/declaration") then
      vim.keymap.set("n", "gD", vim.lsp.buf.declaration, { buf = ev.buf })
    end
    if client:supports_method("textDocument/completion") then
      vim.lsp.completion.enable(true, client.id, ev.buf)
    end
  end,
})

-- whether a language server completes in the current buffer
local function lsp_completes()
  return #vim.lsp.get_clients({ bufnr = 0, method = "textDocument/completion" }) > 0
end

-- accept the selected completion item with <CR>, or the first one where a
-- language server completes, as nvim-cmp did; elsewhere <CR> accepts only
-- an item picked with <C-n> or <C-p>, so that it still ends lines of text
vim.keymap.set("i", "<CR>", function()
  if vim.fn.pumvisible() == 0 then
    return "<CR>"
  elseif vim.fn.complete_info({ "selected" }).selected ~= -1 then
    return "<C-y>"
  elseif lsp_completes() then
    return "<C-n><C-y>"
  end
  return "<CR>"
end, { expr = true })

-- accept the selected completion item, or the first one, with <Tab>;
-- otherwise jump to the next snippet placeholder like the default mapping
vim.keymap.set("i", "<Tab>", function()
  if vim.fn.pumvisible() == 1 then
    return vim.fn.complete_info({ "selected" }).selected == -1 and "<C-n><C-y>" or "<C-y>"
  elseif vim.snippet.active({ direction = 1 }) then
    return "<Cmd>lua vim.snippet.jump(1)<CR>"
  end
  return "<Tab>"
end, { expr = true })

-- request completion from language servers
vim.keymap.set("i", "<C-Space>", function()
  vim.lsp.completion.get()
end)

-- fuzzy search files: fzf
vim.keymap.set("n", "<Leader>fs", "<Cmd>Files!<CR>")
