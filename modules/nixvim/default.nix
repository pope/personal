{
  config,
  pkgs,
  lib,
  ...
}:

{
  imports = [
    ./colorschemes
    ./debugging
    ./editing
    ./folding
    ./ftplugins
    ./git
    ./lsp
    ./lualine
    ./options
    ./telescope
    ./treesitter
    ./ui
  ];

  config = {
    extraPackages = with pkgs; [
      fd
      fzf
      lua-language-server
      nixd
      nixfmt
      ripgrep
      tree-sitter
      wget
    ];

    editorconfig.enable = true;

    plugins.lazy = {
      enable = true;
      # Keep Nixvim's extraFiles (ftplugin/, after/queries/) on rtp after lazy.nvim resets it.
      settings.performance.rtp.paths = [
        "${config.build.extraFiles}"
        "${config.build.extraFiles}/after"
      ];
    };
    plugins.lazy.plugins = with pkgs.vimPlugins; [
      {
        pkg = vim-protobuf;
        ft = [ "proto" ];
      }
      {
        pkg = which-key-nvim;
        event = [ "VeryLazy" ];
        dependencies = [
          nvim-web-devicons
          mini-nvim
        ];
      }
      {
        pkg = toggleterm-nvim;
        cmd = [ "ToggleTerm" ];
        config = true;
      }
    ];

    keymaps = [
      {
        mode = "n";
        key = "<Esc>";
        action = "<cmd>nohlsearch<CR>";
      }
    ];

    autoGroups.restoreCursorPosition = { };
    autoCmd = [
      {
        group = "restoreCursorPosition";
        event = "BufReadPost";
        pattern = "*";
        callback =
          lib.nixvim.mkRaw # lua
            ''
              function()
                if vim.fn.line "'\"" > 0 and vim.fn.line "'\"" <= vim.fn.line "$" then
                  vim.cmd [[execute "normal! g'\""]]
                end
              end
            '';
      }
    ];
  };
}
