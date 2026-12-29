{ lib, ... }:
{
  config = {
    clipboard.register = "unnamedplus";
    globals = {
      mapleader = " ";
      maplocalleader = " ";

      # netrw
      # Inspiration from https://github.com/doom-neovim/doom-nvim/blob/main/lua/doom/modules/features/netrw/init.lua
      netrw_banner = 1; # 0 to disable the banner
      netrw_keepdir = 0; # cwd and browser in sync
      netrw_sort_sequence = "[\\/]$,*"; # dirs before files
      netrw_sizestyle = "H"; # human readable
      netrw_hide = 0; # show all files
      netrw_browse_split = 0; # enter opens in current window
    };
    # Defer netrw_gitignore#Hide() until netrw loads (Neovim 0.12+ ships netrw
    # as an optional pack loaded after init.lua) and skip outside git repos.
    autoGroups.netrwGitignore = { };
    autoCmd = [
      {
        group = "netrwGitignore";
        event = "FileType";
        pattern = "netrw";
        once = true;
        callback =
          lib.nixvim.mkRaw # lua
            ''
              function()
                if vim.fs.root(vim.fn.getcwd(), ".git") then
                  vim.g.netrw_list_hide = vim.fn["netrw_gitignore#Hide"]()
                end
              end
            '';
      }
    ];
    opts =
      let
        sw = 2;
      in
      {
        # line numbers
        number = true;
        relativenumber = true;

        # tabs & indentation
        tabstop = sw;
        shiftwidth = sw;
        softtabstop = sw;
        expandtab = false;
        autoindent = true;
        smartindent = true;

        # word wrapping
        breakindent = true;
        wrap = false;

        # search settings
        hlsearch = true;
        incsearch = true;
        ignorecase = true;
        smartcase = true;

        # input handling
        mouse = "a";
        backspace = "indent,eol,start";
        scrolloff = 4;

        # appearance
        termguicolors = true;
        signcolumn = "yes";
        colorcolumn = "80,100";
        cursorline = true;

        # text folding
        foldcolumn = "0";
        foldlevel = 99;
        foldlevelstart = 99;
        fillchars = {
          fold = "·";
          foldopen = "";
          foldsep = "│";
          foldclose = "";
        };
        foldmethod = "expr";
        foldexpr = "v:lua.vim.treesitter.foldexpr()";
        foldenable = true;

        # panels
        splitbelow = true;
        splitright = true;

        # whitespace display
        listchars = {
          eol = "¬";
          extends = "→";
          nbsp = "+";
          precedes = "←";
          tab = "»·";
          trail = "·";
        };
        list = true;

        completeopt = [
          "fuzzy"
          "menu"
          "menuone"
          "noselect"
          "popup"
        ];

        laststatus = 3;
        winborder = "rounded";

        timeout = true;
        timeoutlen = 500;
      };
  };
}
