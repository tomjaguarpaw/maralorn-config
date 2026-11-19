-- Bootstrap LazyVim
local ai_enabled = vim.env.NVIM_AI == "1"
require("lazy").setup({
	-- Only use packages installed via Nix.
	dev = {
		---@diagnostic disable-next-line: undefined-global
		path = lazyPath, -- This var is set by Nix.
		patterns = { "" },
		fallback = false,
	},
	spec = {
		-- LazyVim config
		-- We try to use the various presets from LazyVim.
		-- Some plugins need manual overrides. All plugins need to be installed via the plugin list in nvim.nix.
		{
			"LazyVim/LazyVim",
			opts = { colorscheme = "catppuccin" },
			import = "lazyvim.plugins",
		},
		{ import = "lazyvim.plugins.extras.lang.haskell" },
		-- Disable conform.nvim for Haskell; HLS handles formatting via formattingProvider
		{
			"stevearc/conform.nvim",
			opts = {
				formatters_by_ft = {
					haskell = {},
				},
			},
		},
		-- Disable nvim-lint hlint for Haskell; HLS already surfaces hlint diagnostics,
		-- running it again via nvim-lint causes duplicate warnings bypassing HLS settings.
		{
			"mfussenegger/nvim-lint",
			opts = {
				linters_by_ft = {
					haskell = {},
				},
			},
		},
		{ import = "lazyvim.plugins.extras.lang.json" },
		{ import = "lazyvim.plugins.extras.lang.markdown" },
		{ import = "lazyvim.plugins.extras.lang.nix" },
		{ import = "lazyvim.plugins.extras.lang.git" },
		{ import = "lazyvim.plugins.extras.lang.python" },
		{ import = "lazyvim.plugins.extras.lang.lean" },
		{ import = "lazyvim.plugins.extras.lang.tailwind" },
		{ import = "lazyvim.plugins.extras.lang.tex" },
		{ import = "lazyvim.plugins.extras.lang.typescript" },
		{ import = "lazyvim.plugins.extras.lang.typst" },
		{ import = "lazyvim.plugins.extras.lang.toml" },
		{ import = "lazyvim.plugins.extras.lang.yaml" },
		{ import = "lazyvim.plugins.extras.coding.yanky" },
		{ import = "lazyvim.plugins.extras.coding.mini-surround" },
		{ import = "lazyvim.plugins.extras.editor.dial" },
		{ import = "lazyvim.plugins.extras.editor.inc-rename" },
		{ import = "lazyvim.plugins.extras.editor.snacks_picker" },
		{ import = "lazyvim.plugins.extras.editor.mini-files" },
		{ import = "lazyvim.plugins.extras.util.gh" },
		{ import = "lazyvim.plugins.extras.util.mini-hipatterns" },
		{ import = "lazyvim.plugins.extras.ui.treesitter-context" },
		{ import = "lazyvim.plugins.extras.ai.copilot", enabled = ai_enabled },
		{ import = "lazyvim.plugins.extras.ai.sidekick", enabled = ai_enabled },
		-- Claude Code IDE integration. Imported after sidekick so it wins the
		-- overlapping <leader>a* keymaps (aa/af/as/ad). Runs a WebSocket MCP
		-- server so Claude sees the current file/selection and LSP diagnostics.
		{ import = "lazyvim.plugins.extras.ai.claudecode", enabled = ai_enabled },
		{
			"folke/sidekick.nvim",
			enabled = ai_enabled,
			opts = {
				cli = {
					win = {
						keys = {
							prompt = false, -- disable <c-p> (used by opencode itself)
						},
					},
				},
			},
			keys = {
				-- Free <c-.> for Claude Code (see the claudecode spec below).
				-- Also disables the sidekick extra's default <c-.> "Focus" binding.
				{ "<c-.>", false },
			},
		},
		-- Toggle the Claude Code terminal with <c-.> (opencode lost this chord).
		{
			"coder/claudecode.nvim",
			enabled = ai_enabled,
			keys = {
				{
					"<c-.>",
					"<cmd>ClaudeCode<cr>",
					desc = "Claude Code (toggle)",
					mode = { "n", "t", "i", "x" },
				},
			},
		},
		-- Color theme
		{
			"catppuccin/nvim",
			name = "catppuccin",
			opts = {
				flavour = "latte",
				-- Comments italic (this is the catppuccin default, kept explicit).
				styles = {
					comments = { "italic" },
				},
				lsp_styles = {
					-- Diagnostic virtual text italic (also the default, kept explicit).
					virtual_text = {
						errors = { "italic" },
						hints = { "italic" },
						warnings = { "italic" },
						information = { "italic" },
						ok = { "italic" },
					},
					-- All diagnostic underlines curly (default is straight "underline").
					underlines = {
						errors = { "undercurl" },
						hints = { "undercurl" },
						warnings = { "undercurl" },
						information = { "undercurl" },
						ok = { "undercurl" },
					},
				},
			},
		},
		{ "folke/tokyonight.nvim", enabled = false },
		-- disable mason.nvim, since we install dependencies via nix
		{ "mason-org/mason-lspconfig.nvim", enabled = false },
		{ "mason-org/mason.nvim", enabled = false },
		-- As recommended by LVfAD
		{ "akinsho/bufferline.nvim", enabled = false },
		-- nvim-treesitter (main branch since nixos 26.05): parsers and their
		-- queries are supplied by nix. Point install_dir at the nix-built dir
		-- (LazyVim only starts highlighting for langs found there, and the main
		-- branch ignores the general runtimepath) and disable the build step so it
		-- never tries to fetch/compile. We deliberately do NOT override `config`,
		-- so LazyVim's own highlight/indent/fold setup runs. `treesitterParsers`
		-- is set by Nix in nvim.nix.
		{
			"nvim-treesitter/nvim-treesitter",
			build = false,
			opts = {
				---@diagnostic disable-next-line: undefined-global
				install_dir = treesitterParsers,
			},
		},
		-- jjui overlay
		-- TODO: try Snacks.terminal.focus instead of toggle once snacks-nvim is updated past 2025-11-18
		{
			"folke/snacks.nvim",
			keys = {
				{
					"<c-j>",
					function()
						Snacks.terminal.focus("jjui", { cwd = vim.fn.getcwd(0) })
					end,
					desc = "jjui (cwd)",
					mode = { "n", "t", "i", "x" },
				},
			},
		},
		-- Plugins without LazyVim presets
		{ "hiphish/rainbow-delimiters.nvim" },
		{
			"okuuva/auto-save.nvim",
			opts = {
				-- Claude Code shows proposed edits in an "acwrite" diff buffer and treats
				-- a save of that buffer as acceptance. Skip those so autosave never
				-- silently auto-approves a Claude edit.
				condition = function(buf)
					return not vim.b[buf].claudecode_diff_tab_name
				end,
			},
		},

		{ "nmac427/guess-indent.nvim", opts = {} },
		{ "lewis6991/gitsigns.nvim", opts = { current_line_blame = true } },
	},
})

-- LazyVim applies the colorscheme during startup before catppuccin has been
-- set up with our merged opts, so catppuccin compiles/applies its cache without
-- the configured styles (italic comments, undercurl underlines) — see its
-- `if not did_setup then M.setup() end` guard in load(). The later setup(opts)
-- recompiles the cache but never re-applies it. Force a recompile + reload once
-- startup has settled so the styles actually take effect.
vim.api.nvim_create_autocmd("User", {
	pattern = "VeryLazy",
	once = true,
	callback = function()
		local catppuccin = require("catppuccin")
		catppuccin.compile()
		catppuccin.load()
	end,
})

-- Show a line at column 120 to indicate long lines
vim.opt.colorcolumn = "120"

-- Haskell concealments
vim.api.nvim_create_autocmd("FileType", {
	pattern = "haskell",
	callback = function()
		vim.opt_local.conceallevel = 2
		vim.fn.matchadd("Conceal", "\\\\\\ze[a-zA-Z_(]", 10, -1, { conceal = "λ" })
	end,
})

-- Haskell tools setup
vim.g.haskell_tools = {
	hls = {
		-- Global default settings. Used when no per-project hls.json is found.
		default_settings = {
			haskell = {
				formattingProvider = "fourmolu",
				sessionLoading = "multipleComponents",
				plugin = {
					ormolu = { config = { external = true } },
					fourmolu = { config = { external = true } },
					semanticTokens = { globalOn = true },
				},
			},
		},
	},
}
