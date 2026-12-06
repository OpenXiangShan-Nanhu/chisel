task("jar")
    set_menu {
        usage = "xmake jar",
        description = "Publish Chisel, the compiler plugin and the Mill plugin under build/maven",
        options = {}
    }
    on_run(function ()
        local root = os.projectdir()
        local upstream = "7.16.0"
        local opts = {curdir = root, envs = {
            CHISEL_RELEASE_PLUGIN_VERSION = upstream,
            CHISEL_BUILD_VERSION = upstream .. "-redrisc.1"
        }}
        local args = {
            "--no-server", "unipublish[2.13].publishJar",
            "+", "plugin.cross[2.13.18].publishJar",
            "+", "mill-plugin.publishJar"
        }
        if is_host("windows") then
            os.execv("powershell", {"-NoProfile", "-Command", "mill", "--%", table.unpack(args)}, opts)
        else
            os.execv("mill", args, opts)
        end
    end)
task_end()

task("release")
    set_menu {
        usage = "xmake release [options]",
        description = "Package Chisel jars and publish the latest GitHub release",
        options = {
            {"t", "tag", "kv", nil, "Use chisel-redrisc-YYMMDD-rN (default: today's next revision)"},
            {"r", "repo", "kv", nil, "GitHub OWNER/REPO (default: origin)"},
            {nil, "dry-run", "k", nil, "Build the archive and print the command using only local tags"}
        }
    }
    on_run(function ()
        import("core.base.option")
        import("core.base.task")

        local tag = option.get("tag")
        local repo = option.get("repo")
        local dryrun = option.get("dry-run")
        local pattern = "^chisel%-redrisc%-(%d%d%d%d%d%d)%-r(%d+)$"
        assert(not tag or tag:match(pattern), "Invalid tag, expected chisel-redrisc-YYMMDD-rN")
        if not repo then
            local origin = os.iorun("git remote get-url origin"):trim():gsub("%.git$", "")
            repo = origin:match("^git@github%.com:(.+)$") or origin:match("^https://github%.com/(.+)$")
        end
        assert(repo and repo:match("^[%w%-]+/[%w_.%-]+$"), "Specify a GitHub repository with --repo=OWNER/REPO")

        task.run("jar")
        local today = os.date("%y%m%d")
        local tags = os.iorunv("git", {"tag", "-l", "chisel-redrisc-*"})
        if not dryrun then
            os.runv("gh", {"--version"})
            tags = tags .. "\n" .. os.iorunv("gh", {"api", "repos/" .. repo .. "/releases?per_page=100",
                                                   "--paginate", "--jq", ".[].tag_name"})
        end
        local revision = 0
        for existing in tags:gmatch("[^\r\n]+") do
            assert(dryrun or existing ~= tag, "Tag already exists: " .. existing)
            local date, n = existing:match(pattern)
            if date == today then
                revision = math.max(revision, tonumber(n) + 1)
            end
        end
        tag = tag or "chisel-redrisc-" .. today .. "-r" .. revision

        local archive = "build/release/" .. tag .. ".tar.gz"
        io.writefile("build/maven/VERSION", tag .. "\n")
        os.mkdir("build/release")
        os.rm(archive)
        os.execv("tar", {"-czf", archive, "-C", "build/maven", "."})

        local args = {"release", "create", tag, archive, "--repo", repo, "--title", tag, "--latest", "--generate-notes"}
        if dryrun then
            print("Archive: " .. archive)
            print("gh " .. os.args(args))
            return
        end
        os.execv("gh", args)
    end)
task_end()
