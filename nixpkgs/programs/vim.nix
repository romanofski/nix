{ pkgs, ... }:

let
  config = ./vim/config.vim;
in {
  programs.neovim = {
    enable = true;
    plugins = with pkgs.vimPlugins; [
      coc-nvim
      nvim-treesitter
      bufexplorer
      vim-colors-solarized
      ctrlp-vim
      vim-nix
      vim-airline
      vim-surround
    ];
    vimAlias = true;
    withNodeJs = true;
    withPython3 = true;
    withRuby = false;
    extraConfig = builtins.readFile config + "\n";
  };
}
