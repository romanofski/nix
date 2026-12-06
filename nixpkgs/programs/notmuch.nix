{ pkgs, ... }:

{
  programs.notmuch = {
    enable = true;
    settings = {
      search={
        excludeTags=["deleted" "spam"];
      };
      maildir = {
        synchronizeFlags=false;
      };
      new = {
        tags=["unread" "inbox"];
      };
    };
  };
}
