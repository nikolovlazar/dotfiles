return {
  {
    'miikanissi/modus-themes.nvim',
    lazy = false,
    priority = 1000,
    config = function()
      vim.cmd [[colorscheme modus_vivendi]]
    end,
  },
  -- Colorscheme toolkit some themes are built on (zenbones and friends), so
  -- `:FzfLua awesome_colorschemes` can preview them. lazy.nvim loads it the
  -- first time something does `require 'lush'`.
  { 'rktjmp/lush.nvim', lazy = true },
}
