_: {
  perSystem = _: {
    treefmt = {
      projectRootFile = ".git/config";

      # Nix
      programs.nixfmt.enable = true;

      # Haskell
      programs.ormolu.enable = true;
      programs.cabal-fmt.enable = true;
      programs.hlint.enable = true;

      # GitHub Actions
      programs.actionlint.enable = true;

      # Markdown
      programs.mdformat.enable = true;
      # Keep the YAML front matter of agent skills (SKILL.md) intact
      programs.mdformat.plugins = ps: [ ps.mdformat-frontmatter ];

      # ShellScript
      programs.shellcheck.enable = true;
      programs.shfmt.enable = true;
    };
  };
}
