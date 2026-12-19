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

      # Python: ruff-check (which fixes) runs before ruff-format, as ruff recommends
      programs.ruff-check.enable = true;
      programs.ruff-format.enable = true;
      settings.formatter.ruff-check.priority = 1;
      settings.formatter.ruff-format.priority = 2;
    };
  };
}
