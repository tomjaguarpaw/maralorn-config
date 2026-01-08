-- Bootstrap LazyVim
-- TODO:
-- * get Copilot (Chat) to work
require("lazy").setup({
	-- Only use packages installed via Nix.
	dev = {
		path = lazyPath, -- This var is set by Nix.
		patterns = { "" },
		fallback = false,
	},
	spec = {
		-- LazyVim config
		{
			"LazyVim/LazyVim",
			opts = { colorscheme = "catppuccin" },
			import = "lazyvim.plugins",
		},
		{ import = "lazyvim.plugins.extras.lang.haskell" },
		{ import = "lazyvim.plugins.extras.lang.json" },
		{ import = "lazyvim.plugins.extras.lang.markdown" },
		{ import = "lazyvim.plugins.extras.lang.nix" },
		{ import = "lazyvim.plugins.extras.lang.git" },
		{ import = "lazyvim.plugins.extras.lang.python" },
		{ import = "lazyvim.plugins.extras.lang.lean" },
		{ import = "lazyvim.plugins.extras.lang.tailwind" },
		{ import = "lazyvim.plugins.extras.lang.typst" },
		{ import = "lazyvim.plugins.extras.lang.toml" },
		{ import = "lazyvim.plugins.extras.lang.yaml" },
		{ import = "lazyvim.plugins.extras.ai.copilot" },
		{ import = "lazyvim.plugins.extras.ai.copilot-chat" },
		{ import = "lazyvim.plugins.extras.coding.yanky" },
		{ import = "lazyvim.plugins.extras.editor.dial" },
		{ import = "lazyvim.plugins.extras.editor.inc-rename" },
		{ import = "lazyvim.plugins.extras.editor.snacks_explorer" },
		{ import = "lazyvim.plugins.extras.editor.snacks_picker" },
		{ import = "lazyvim.plugins.extras.util.gh" },
		{
			"catppucin/nvim",
			name = "catppuccin",
			opts = { flavour = "latte" },
		},
		{ "folke/tokyonight.nvim", enabled = false },
		-- disable mason.nvim, use programs.neovim.extraPackages
		{ "mason-org/mason-lspconfig.nvim", enabled = false },
		{ "mason-org/mason.nvim", enabled = false },
		{ "nvim-treesitter/nvim-treesitter", config = function(_, _) end }, -- This is ridiculous, but it surpresses a warning
		{ "nvim-treesitter/nvim-treesitter-textobjects", enabled = false }, -- This also surpresses a warning.
		{ "hiphish/rainbow-delimiters.nvim" },
		{ "okuuva/auto-save.nvim", opts = {} }, -- These empty opts seem to be required for the plugin to be active
		{ "CopilotC-Nvim/CopilotChat.nvim", opts = { model = "claude-sonnet-4.5" } },
	},
})

-- Haskell tools setup
vim.g.haskell_tools = {
	hls = {
		settings = {
			haskell = {
				formattingProvider = "fourmolu",
			},
		},
	},
}
