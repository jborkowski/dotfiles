-- Cargo.toml crate version info and completion.
return {
  'saecki/crates.nvim',
  tag = 'stable',
  event = "BufRead Cargo.toml",
  opts = {},
}
