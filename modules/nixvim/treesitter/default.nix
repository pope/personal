{
  pkgs,
  lib,
  inputs,
  ...
}:

let
  soy-treesitter = inputs.tree-sitter-soy.packages.${pkgs.stdenv.hostPlatform.system}.nvim;

  # Create one path to hold all of the grammars. This greatly reduces the number of paths
  # that vim needs to search as opposed to adding each grammar individually.
  parsersPath = pkgs.symlinkJoin {
    name = "treesitter-parsers";
    paths =
      pkgs.vimPlugins.nvim-treesitter.withAllGrammars.dependencies
      ++ (builtins.attrValues pkgs.vimPlugins.nvim-treesitter.queries)
      ++ [
        soy-treesitter
      ];
  };

  mkSelectMap =
    lhs: query: desc: # lua
    ''
      vim.keymap.set({ "x", "o" }, "${lhs}", function()
        ts_select.select_textobject("${query}", "textobjects")
      end, { desc = "${desc}" })
    '';

  mkMoveMap =
    fn: lhs: query: group: desc: # lua
    ''
      vim.keymap.set({ "n", "x", "o" }, "${lhs}", function()
        ts_move.${fn}("${query}", "${group}")
      end, { desc = "${desc}" })
    '';

  mkSwapMap =
    fn: lhs: query: desc: # lua
    ''
      vim.keymap.set("n", "${lhs}", function()
        ts_swap.${fn}("${query}")
      end, { desc = "${desc}" })
    '';

  mkRepeatMap =
    key: cmd: # lua
    ''
      vim.keymap.set({ "n", "x", "o" }, "${key}", ts_repeat_move.${cmd})
    '';

  mkRepeatExprMap =
    key: # lua
    ''
      vim.keymap.set({ "n", "x", "o" }, "${key}", ts_repeat_move.builtin_${key}_expr, { expr = true })
    '';

  selectMappings = lib.concatStringsSep "\n" [
    (mkSelectMap "a=" "@assignment.outer" "Select outer part of an assignment")
    (mkSelectMap "i=" "@assignment.inner" "Select inner part of an assignment")
    (mkSelectMap "l=" "@assignment.lhs" "Select left hand side of an assignment")
    (mkSelectMap "r=" "@assignment.rhs" "Select right hand side of an assignment")

    # works for javascript/typescript files (custom capture in after/queries/ecma/textobjects.scm)
    (mkSelectMap "a:" "@property.outer" "Select outer part of an object property")
    (mkSelectMap "i:" "@property.inner" "Select inner part of an object property")
    (mkSelectMap "l:" "@property.lhs" "Select left part of an object property")
    (mkSelectMap "r:" "@property.rhs" "Select right part of an object property")

    (mkSelectMap "aa" "@parameter.outer" "Select outer part of a parameter/argument")
    (mkSelectMap "ia" "@parameter.inner" "Select inner part of a parameter/argument")

    (mkSelectMap "ai" "@conditional.outer" "Select outer part of a conditional")
    (mkSelectMap "ii" "@conditional.inner" "Select inner part of a conditional")

    (mkSelectMap "al" "@loop.outer" "Select outer part of a loop")
    (mkSelectMap "il" "@loop.inner" "Select inner part of a loop")

    (mkSelectMap "af" "@call.outer" "Select outer part of a function call")
    (mkSelectMap "if" "@call.inner" "Select inner part of a function call")

    (mkSelectMap "am" "@function.outer" "Select outer part of a method/function definition")
    (mkSelectMap "im" "@function.inner" "Select inner part of a method/function definition")

    (mkSelectMap "ac" "@class.outer" "Select outer part of a class")
    (mkSelectMap "ic" "@class.inner" "Select inner part of a class")
  ];

  moveMappings = lib.concatStringsSep "\n" [
    # goto_next_start
    (mkMoveMap "goto_next_start" "]f" "@call.outer" "textobjects" "Next function call start")
    (mkMoveMap "goto_next_start" "]m" "@function.outer" "textobjects" "Next method/function def start")
    (mkMoveMap "goto_next_start" "]c" "@class.outer" "textobjects" "Next class start")
    (mkMoveMap "goto_next_start" "]i" "@conditional.outer" "textobjects" "Next conditional start")
    (mkMoveMap "goto_next_start" "]l" "@loop.outer" "textobjects" "Next loop start")
    (mkMoveMap "goto_next_start" "]s" "@local.scope" "locals" "Next scope")
    (mkMoveMap "goto_next_start" "]z" "@fold" "folds" "Next fold")

    # goto_next_end
    (mkMoveMap "goto_next_end" "]F" "@call.outer" "textobjects" "Next function call end")
    (mkMoveMap "goto_next_end" "]M" "@function.outer" "textobjects" "Next method/function def end")
    (mkMoveMap "goto_next_end" "]C" "@class.outer" "textobjects" "Next class end")
    (mkMoveMap "goto_next_end" "]I" "@conditional.outer" "textobjects" "Next conditional end")
    (mkMoveMap "goto_next_end" "]L" "@loop.outer" "textobjects" "Next loop end")

    # goto_previous_start
    (mkMoveMap "goto_previous_start" "[f" "@call.outer" "textobjects" "Prev function call start")
    (mkMoveMap "goto_previous_start" "[m" "@function.outer" "textobjects"
      "Prev method/function def start"
    )
    (mkMoveMap "goto_previous_start" "[c" "@class.outer" "textobjects" "Prev class start")
    (mkMoveMap "goto_previous_start" "[i" "@conditional.outer" "textobjects" "Prev conditional start")
    (mkMoveMap "goto_previous_start" "[l" "@loop.outer" "textobjects" "Prev loop start")

    # goto_previous_end
    (mkMoveMap "goto_previous_end" "[F" "@call.outer" "textobjects" "Prev function call end")
    (mkMoveMap "goto_previous_end" "[M" "@function.outer" "textobjects" "Prev method/function def end")
    (mkMoveMap "goto_previous_end" "[C" "@class.outer" "textobjects" "Prev class end")
    (mkMoveMap "goto_previous_end" "[I" "@conditional.outer" "textobjects" "Prev conditional end")
    (mkMoveMap "goto_previous_end" "[L" "@loop.outer" "textobjects" "Prev loop end")
  ];

  swapMappings = lib.concatStringsSep "\n" [
    (mkSwapMap "swap_next" "<leader>na" "@parameter.inner" "Swap parameter/argument with next")
    (mkSwapMap "swap_next" "<leader>n:" "@property.outer" "Swap object property with next")
    (mkSwapMap "swap_next" "<leader>nm" "@function.outer" "Swap function with next")
    (mkSwapMap "swap_previous" "<leader>pa" "@parameter.inner" "Swap parameter/argument with prev")
    (mkSwapMap "swap_previous" "<leader>p:" "@property.outer" "Swap object property with prev")
    (mkSwapMap "swap_previous" "<leader>pm" "@function.outer" "Swap function with previous")
  ];
in
{
  config = {
    plugins.lazy.plugins = with pkgs.vimPlugins; [
      {
        pkg = nvim-treesitter;
        # nvim-treesitter main branch does not support lazy-loading.
        lazy = false;
        dependencies = [
          nvim-treesitter-textobjects
          rainbow-delimiters-nvim
        ];
        init = # lua
          ''
            function()
              -- Put treesitter path as first entry in rtp
              vim.opt.rtp:prepend("${parsersPath}")
            end
          '';
        config = # lua
          ''
            function()
              local augroup = vim.api.nvim_create_augroup("my_treesitter", { clear = true })
              vim.api.nvim_create_autocmd("FileType", {
                group = augroup,
                pattern = "*",
                callback = function(args)
                  local buf = args.buf
                  local lang = vim.treesitter.language.get_lang(vim.bo[buf].filetype)
                  if not lang or not vim.treesitter.language.add(lang) then
                    return
                  end
                  if vim.treesitter.query.get(lang, "highlights") then
                    vim.treesitter.start(buf, lang)
                  end
                  if vim.treesitter.query.get(lang, "indents") then
                    vim.bo[buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
                  end
                end,
              })

              -- Extra incremental selection shortcuts delegating to Neovim's built-in an/in
              vim.keymap.set("n", "<C-space>", "van", { remap = true, desc = "Init treesitter selection" })
              vim.keymap.set("x", "<C-space>", "an", { remap = true, desc = "Expand treesitter selection" })
              vim.keymap.set("x", "<bs>", "in", { remap = true, desc = "Shrink treesitter selection" })

              require("nvim-treesitter-textobjects").setup({
                select = { lookahead = true },
                move = { set_jumps = true },
              })
              local ts_select = require("nvim-treesitter-textobjects.select")
              local ts_move = require("nvim-treesitter-textobjects.move")
              local ts_swap = require("nvim-treesitter-textobjects.swap")
              local ts_repeat_move = require("nvim-treesitter-textobjects.repeatable_move")

              ${selectMappings}
              ${moveMappings}
              ${swapMappings}

              -- vim way: ; goes to the direction you were moving.
              ${mkRepeatMap ";" "repeat_last_move"}
              ${mkRepeatMap "," "repeat_last_move_opposite"}
              -- Make builtin f, F, t, T also repeatable with ; and ,
              ${mkRepeatExprMap "f"}
              ${mkRepeatExprMap "F"}
              ${mkRepeatExprMap "t"}
              ${mkRepeatExprMap "T"}
            end
          '';
      }
    ];
    extraFiles = {
      "after/queries/ecma/textobjects.scm".source = ./treesitter-extra/after/queries/ecma/textobjects.scm;
      "after/queries/nix/injections.scm".source = ./treesitter-extra/after/queries/nix/injections.scm;
    };
  };
}
