return {
    {
        "MeanderingProgrammer/render-markdown.nvim",
        ft = "markdown",
        dependencies = { "nvim-treesitter/nvim-treesitter", "nvim-mini/mini.icons" },
        ---@module 'render-markdown'
        ---@type render.md.UserConfig
        opts = {},
    },
    {
        "tadmccorkle/markdown.nvim",
        ft = "markdown",
        opts = {
            mappings = {
                -- the defaults (ds/cs) shadow nvim-surround in markdown buffers
                inline_surround_delete = "gsd",
                inline_surround_change = "gsc",
            },
        },
    },
}
