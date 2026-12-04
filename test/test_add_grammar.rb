require_relative "./helper"
require "fileutils"
require "open3"
require "tmpdir"

class TestAddGrammar < Minitest::Test
  ROOT = File.expand_path("../..", __FILE__)

  def self.fixture_root
    @fixture_root ||= begin
      dir = Dir.mktmpdir("linguist_add_grammar_fixtures")
      Minitest.after_run { FileUtils.rm_rf(dir) }
      remotes = File.join(dir, "remotes")
      bin_dir = File.join(dir, "bin")
      template = File.join(dir, "template_repo")
      FileUtils.mkdir_p([remotes, bin_dir])

      env = {
        "GIT_CONFIG_COUNT" => "2",
        "GIT_CONFIG_KEY_0" => "protocol.file.allow",
        "GIT_CONFIG_VALUE_0" => "always",
        "GIT_CONFIG_KEY_1" => "url.file://#{remotes}/.insteadOf",
        "GIT_CONFIG_VALUE_1" => "https://github.com/"
      }

      create_remote = lambda do |rel_path, files|
        rdir = File.join(remotes, "#{rel_path}.git")
        FileUtils.mkdir_p(rdir)
        run_fixture_cmd(env, "git", "init", "-q", rdir)
        run_fixture_cmd(env, "git", "-C", rdir, "config", "user.name", "Test User")
        run_fixture_cmd(env, "git", "-C", rdir, "config", "user.email", "test@example.com")
        run_fixture_cmd(env, "git", "-C", rdir, "config", "--local", "commit.gpgsign", "false")
        files.each do |name, content|
          path = File.join(rdir, name)
          FileUtils.mkdir_p(File.dirname(path))
          File.write(path, content)
        end
        run_fixture_cmd(env, "git", "-C", rdir, "add", ".")
        run_fixture_cmd(env, "git", "-C", rdir, "commit", "-q", "-m", "Initial commit")
      end

      create_remote.call("owner/old-grammar", "old.tmLanguage" => "old grammar\n")
      create_remote.call("owner/new-grammar", "new.tmLanguage" => "new grammar\n")
      create_remote.call("owner/other-grammar", "other.tmLanguage" => "other grammar\n")
      create_remote.call("other/old-grammar", "replacement.tmLanguage" => "replacement grammar\n")

      empty_remote = File.join(remotes, "owner/empty-grammar.git")
      FileUtils.mkdir_p(empty_remote)
      run_fixture_cmd(env, "git", "init", "-q", empty_remote)

      write_exec = lambda do |path, content|
        File.write(path, content)
        File.chmod(0o755, path)
      end

      write_exec.call(File.join(bin_dir, "docker"), <<~SH)
        #!/bin/sh
        exit 0
      SH

      write_exec.call(File.join(bin_dir, "bundle"), <<~SH)
        #!/bin/sh
        set -e
        shift # exec
        case "$1" in
          licensed)
            mkdir -p vendor/licenses/git_submodule
            for f in vendor/licenses/git_submodule/*.dep.yml; do
              [ -f "$f" ] || continue
              name=$(basename "$f" .dep.yml)
              if [ ! -d "vendor/grammars/$name" ]; then
                rm -f "$f"
              fi
            done
            for d in vendor/grammars/*; do
              [ -d "$d" ] || continue
              name=$(basename "$d")
              printf 'name: %s\\n' "$name" > "vendor/licenses/git_submodule/$name.dep.yml"
            done
            if [ "${FAIL_STAGE:-}" = "licensed" ]; then
              echo "simulated licensed failure" >&2
              exit 1
            fi
            ;;
          rake)
            if [ "${FAIL_STAGE:-}" = "rake_samples" ]; then
              echo "simulated rake samples failure" >&2
              exit 1
            fi
            ;;
        esac
      SH

      FileUtils.mkdir_p([
        File.join(template, "script"),
        File.join(template, "lib/linguist"),
        File.join(template, "vendor/licenses/git_submodule")
      ])
      run_fixture_cmd(env, "git", "init", "-q", template)
      run_fixture_cmd(env, "git", "-C", template, "config", "user.name", "Test User")
      run_fixture_cmd(env, "git", "-C", template, "config", "user.email", "test@example.com")
      run_fixture_cmd(env, "git", "-C", template, "config", "--local", "commit.gpgsign", "false")

      %w[add-grammar normalise-url sort-submodules].each do |name|
        dest = File.join(template, "script", name)
        FileUtils.cp(File.join(ROOT, "script", name), dest)
        File.chmod(0o755, dest)
      end

      write_exec.call(File.join(template, "script/grammar-compiler"), <<~SH)
        #!/bin/sh
        set -e
        mkdir -p grammars
        printf '%s\\n' "$*" >> compiler.log
        case "$1" in
          update)
            if [ "${FAIL_STAGE:-}" = "compiler_update" ]; then
              echo "simulated update failure" >&2
              exit 1
            fi
            : > grammars.yml
            for d in vendor/grammars/*; do
              [ -d "$d" ] || continue
              printf '%s:\\n- source.%s\\n' "$d" "$(basename "$d")" >> grammars.yml
            done
            ;;
          add)
            if [ "${SLEEP_STAGE:-}" = "compiler_add" ]; then
              : > "$SLEEP_MARKER"
              sleep 30
            fi
            if [ "${FAIL_STAGE:-}" = "compiler_add" ]; then
              echo "Compilation failed. Aborting" >&2
              exit 255
            fi
            printf '%s:\\n- source.%s\\n' "$2" "$(basename "$2")" >> grammars.yml
            ;;
        esac
      SH

      write_exec.call(File.join(template, "script/list-grammars"), <<~SH)
        #!/bin/sh
        set -e
        if [ "${FAIL_STAGE:-}" = "list_grammars" ]; then
          echo "simulated list-grammars failure" >&2
          exit 1
        fi
        {
          echo "<!-- header -->"
          for d in vendor/grammars/*; do
            [ -d "$d" ] || continue
            printf -- '- %s\\n' "$(basename "$d")"
          done
        } > vendor/README.md
      SH

      File.write(File.join(template, "lib/linguist/languages.yml"), "Test:\n  tm_scope: source.old\n")
      File.write(File.join(template, "grammars.yml"), "vendor/grammars/old-grammar:\n- source.old-grammar\n")
      File.write(File.join(template, "vendor/README.md"), "<!-- header -->\n- old-grammar\n")
      File.write(File.join(template, "vendor/licenses/git_submodule/old-grammar.dep.yml"), "name: old-grammar\n")
      File.write(File.join(template, ".gitignore"), "/grammars\n/compiler.log\n")

      run_fixture_cmd(env, "git", "-C", template, "submodule", "add", "-q", "https://github.com/owner/old-grammar.git", "vendor/grammars/old-grammar")
      run_fixture_cmd(env, "git", "-C", template, "add", ".")
      run_fixture_cmd(env, "git", "-C", template, "commit", "-q", "-m", "Initial repo setup")

      # Simulate a contributor with BOTH staged and unstaged edits in languages.yml
      File.write(File.join(template, "lib/linguist/languages.yml"), "Test:\n  tm_scope: source.staged\n")
      run_fixture_cmd(env, "git", "-C", template, "add", "lib/linguist/languages.yml")
      File.write(File.join(template, "lib/linguist/languages.yml"), "Test:\n  tm_scope: source.unstaged\n")

      dir
    end
  end

  def self.run_fixture_cmd(env, *args)
    stdout, stderr, status = Open3.capture3(env, *args)
    raise "#{args.join(" ")} failed:\n#{stdout}\n#{stderr}" unless status.success?
    stdout
  end

  def setup
    fixture = self.class.fixture_root
    @remotes_dir = File.join(fixture, "remotes")
    @bin_dir = File.join(fixture, "bin")

    @work_dir = Dir.mktmpdir("linguist_add_grammar_case")
    @tmp_dir = File.join(@work_dir, "tmp")
    @repo_dir = File.join(@work_dir, "repo")
    FileUtils.mkdir_p(@tmp_dir)
    FileUtils.cp_r(File.join(fixture, "template_repo"), @repo_dir)
  end

  def teardown
    FileUtils.rm_rf(@work_dir)
  end

  def test_typo_url_without_replace_leaves_repo_untouched
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar("https://github.com/owner/nonexistent-typo")

    refute status.success?, "Expected add-grammar to fail for nonexistent URL"
    assert_match(/Unable to access repository/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    refute File.exist?(File.join(@repo_dir, "compiler.log")), "Should fail before invoking grammar-compiler"
    assert_no_temp_backups
  end

  def test_typo_url_with_replace_does_not_remove_existing_submodule
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar("--replace", "old-grammar", "https://github.com/owner/nonexistent-typo")

    refute status.success?, "Expected add-grammar --replace to fail for nonexistent URL"
    assert_match(/Unable to access repository/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    refute File.exist?(File.join(@repo_dir, "compiler.log")), "Should fail before invoking grammar-compiler"
    assert_no_temp_backups
  end

  def test_empty_remote_repo_fails_before_mutating
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar("--replace", "old-grammar", "https://github.com/owner/empty-grammar")

    refute status.success?, "Expected add-grammar to fail for empty repository"
    assert_match(/has no commits/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_replace_nonexistent_submodule_reports_name_and_leaves_repo_untouched
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar("--replace", "does-not-exist", "https://github.com/owner/new-grammar")

    refute status.success?
    assert_match(/Submodule 'does-not-exist' does not exist/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_replace_missing_or_empty_argument_exits_with_usage
    _stdout, stderr, status = run_add_grammar("--replace")
    assert_equal 2, status.exitstatus
    assert_match(/--replace submodule/, stderr)

    _stdout, stderr, status = run_add_grammar("--replace=", "https://github.com/owner/new-grammar")
    assert_equal 2, status.exitstatus
    assert_match(/--replace submodule/, stderr)
  end

  def test_replace_colliding_with_different_existing_submodule_fails_before_mutating
    run_git("submodule", "add", "-q", "https://github.com/owner/other-grammar.git", "vendor/grammars/other-grammar")
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar("--replace", "old-grammar", "https://github.com/owner/other-grammar")

    refute status.success?
    assert_match(/already exists and is not 'vendor\/grammars\/old-grammar'/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_rollback_when_grammar_compiler_add_fails_without_replace
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "compiler_add" }
    )

    refute status.success?
    assert_match(/Compilation failed/, stderr)
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    refute Dir.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar"))
    refute Dir.exist?(File.join(@repo_dir, ".git/modules/vendor/grammars/new-grammar"))
    refute Dir.exist?(File.join(@repo_dir, "grammars"))
    assert_no_temp_backups
  end

  def test_rollback_when_grammar_compiler_add_fails_with_replace
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "--replace", "vendor/grammars/OLD-GRAMMAR/", "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "compiler_add" }
    )

    refute status.success?
    assert_match(/Compilation failed/, stderr)
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    refute Dir.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar"))
    refute Dir.exist?(File.join(@repo_dir, ".git/modules/vendor/grammars/new-grammar"))
    assert_equal "old grammar\n", File.read(File.join(@repo_dir, "vendor/grammars/old-grammar/old.tmLanguage"))
    assert_no_temp_backups
  end

  def test_rollback_when_replacing_with_same_submodule_name_fails
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "--replace", "old-grammar", "https://github.com/other/old-grammar",
      env: { "FAIL_STAGE" => "compiler_add" }
    )

    refute status.success?
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert File.exist?(File.join(@repo_dir, "vendor/grammars/old-grammar/old.tmLanguage"))
    refute File.exist?(File.join(@repo_dir, "vendor/grammars/old-grammar/replacement.tmLanguage"))
    assert_no_temp_backups
  end

  def test_rollback_when_grammar_compiler_update_fails_prints_output
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "compiler_update" }
    )

    refute status.success?
    assert_match(/simulated update failure/, stderr)
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_rollback_when_licensed_cache_fails
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "licensed" }
    )

    refute status.success?
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_rollback_when_list_grammars_fails
    before = snapshot_repo_state

    _stdout, stderr, status = run_add_grammar(
      "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "list_grammars" }
    )

    refute status.success?
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state)
    assert_no_temp_backups
  end

  def test_rollback_on_signal_interruption
    before = snapshot_repo_state
    marker = File.join(@work_dir, "in_compiler_add")

    pid = spawn(
      test_env("SLEEP_STAGE" => "compiler_add", "SLEEP_MARKER" => marker),
      File.join(@repo_dir, "script/add-grammar"),
      "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      chdir: @repo_dir,
      pgroup: true,
      out: File::NULL,
      err: File::NULL
    )

    deadline = Time.now + 10
    sleep 0.05 until File.exist?(marker) || Time.now > deadline
    assert File.exist?(marker), "Timed out waiting for script to reach grammar-compiler add"

    Process.kill("INT", -pid)
    _, status = Process.wait2(pid)

    refute status.success?
    assert_repo_state_equal(before, snapshot_repo_state)
    refute Dir.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar"))
    refute Dir.exist?(File.join(@repo_dir, ".git/modules/vendor/grammars/new-grammar"))
    assert_no_temp_backups
  end

  def test_stale_git_module_dir_is_cleared_on_success_and_restored_on_rollback
    stale_dir = File.join(@repo_dir, ".git/modules/vendor/grammars/new-grammar")
    FileUtils.cp_r(File.join(@repo_dir, ".git/modules/vendor/grammars/old-grammar"), stale_dir)
    File.write(File.join(stale_dir, "stale-marker"), "marker\n")

    # Failure should restore the pre-existing stale module directory
    _stdout, _stderr, status = run_add_grammar(
      "https://github.com/owner/new-grammar",
      env: { "FAIL_STAGE" => "compiler_add" }
    )
    refute status.success?
    assert File.exist?(File.join(stale_dir, "stale-marker"))

    # Success should clone the requested repo instead of reactivating the stale module
    _stdout, stderr, status = run_add_grammar("https://github.com/owner/new-grammar")
    assert status.success?, "Expected success, got stderr: #{stderr}"
    assert File.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar/new.tmLanguage"))
    refute File.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar/old.tmLanguage"))
    assert_no_temp_backups
  end

  def test_success_add_and_replace_with_quiet_flag_from_subdirectory
    stdout, stderr, status = run_add_grammar(
      "-q", "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      chdir: File.join(@repo_dir, "vendor")
    )

    assert status.success?, "Expected success, got stderr: #{stderr}"
    refute_match(/Checking Docker|Verifying repository URL|Deregistering submodule|Registering new submodule/, stdout)
    refute Dir.exist?(File.join(@repo_dir, "vendor/grammars/old-grammar"))
    refute Dir.exist?(File.join(@repo_dir, ".git/modules/vendor/grammars/old-grammar"))
    assert File.exist?(File.join(@repo_dir, "vendor/grammars/new-grammar/new.tmLanguage"))
    assert_match(%r{vendor/grammars/new-grammar}, File.read(File.join(@repo_dir, ".gitmodules")))
    refute_match(%r{vendor/grammars/old-grammar}, File.read(File.join(@repo_dir, ".gitmodules")))
    assert_match(%r{vendor/grammars/new-grammar}, File.read(File.join(@repo_dir, "grammars.yml")))
    assert File.exist?(File.join(@repo_dir, "vendor/licenses/git_submodule/new-grammar.dep.yml"))
    refute File.exist?(File.join(@repo_dir, "vendor/licenses/git_submodule/old-grammar.dep.yml"))
    assert_match(/new-grammar/, File.read(File.join(@repo_dir, "vendor/README.md")))
    assert_no_temp_backups
  end

  def test_replace_works_on_uninitialized_submodule_and_rolls_back_cleanly
    clone_dir = File.join(@work_dir, "fresh-clone")
    run_cmd("git", "clone", "-q", @repo_dir, clone_dir)
    run_cmd("git", "-C", clone_dir, "config", "user.name", "Test User")
    run_cmd("git", "-C", clone_dir, "config", "user.email", "test@example.com")
    run_cmd("git", "-C", clone_dir, "config", "--local", "commit.gpgsign", "false")

    # Preserve dirty user edits in the fresh clone too
    File.write(File.join(clone_dir, "lib/linguist/languages.yml"), "Test:\n  tm_scope: source.new\n")
    before = snapshot_repo_state(clone_dir)

    _stdout, stderr, status = run_add_grammar(
      "--replace", "old-grammar", "https://github.com/owner/new-grammar",
      chdir: clone_dir,
      env: { "FAIL_STAGE" => "compiler_add" }
    )

    refute status.success?
    assert_match(/reverting changes/, stderr)
    assert_repo_state_equal(before, snapshot_repo_state(clone_dir))
    assert_no_temp_backups
  end

  private

  def test_env(extra = {})
    {
      "PATH" => "#{@bin_dir}:#{ENV["PATH"]}",
      "TMPDIR" => @tmp_dir,
      "GIT_CONFIG_COUNT" => "2",
      "GIT_CONFIG_KEY_0" => "protocol.file.allow",
      "GIT_CONFIG_VALUE_0" => "always",
      "GIT_CONFIG_KEY_1" => "url.file://#{@remotes_dir}/.insteadOf",
      "GIT_CONFIG_VALUE_1" => "https://github.com/"
    }.merge(extra)
  end

  def run_add_grammar(*args, chdir: @repo_dir, env: {})
    script = File.join(chdir, "script/add-grammar")
    script = File.join(@repo_dir, "script/add-grammar") unless File.exist?(script)
    cmd = ENV["ADD_GRAMMAR_SHELL"] ? [ENV["ADD_GRAMMAR_SHELL"], script, *args] : [script, *args]
    Open3.capture3(test_env(env), *cmd, chdir: chdir)
  end

  def run_git(*args, dir: @repo_dir)
    stdout, stderr, status = Open3.capture3(test_env, "git", *args, chdir: dir)
    raise "git #{args.join(" ")} failed:\n#{stdout}\n#{stderr}" unless status.success?
    stdout
  end

  def run_cmd(*args)
    stdout, stderr, status = Open3.capture3(test_env, *args)
    raise "#{args.join(" ")} failed:\n#{stdout}\n#{stderr}" unless status.success?
    stdout
  end

  def snapshot_repo_state(dir = @repo_dir)
    licenses = Dir.glob(File.join(dir, "vendor/licenses/**/*")).select { |p| File.file?(p) }.sort.each_with_object({}) do |p, h|
      h[p.sub("#{dir}/", "")] = File.read(p)
    end
    submodules = Dir.glob(File.join(dir, "vendor/grammars/*")).sort.each_with_object({}) do |p, h|
      rel = p.sub("#{dir}/", "")
      h[rel] = Dir.glob("#{p}/**/*", File::FNM_DOTMATCH).reject { |f| f.end_with?("/.", "/..") }.sort.map { |f| f.sub("#{p}/", "") }
    end
    {
      status: run_git("status", "--porcelain=v1", dir: dir),
      diff: run_git("diff", dir: dir),
      diff_cached: run_git("diff", "--cached", dir: dir),
      submodule_status: run_git("submodule", "status", dir: dir),
      gitmodules: File.read(File.join(dir, ".gitmodules")),
      grammars_yml: File.read(File.join(dir, "grammars.yml")),
      readme: File.read(File.join(dir, "vendor/README.md")),
      languages_yml: File.read(File.join(dir, "lib/linguist/languages.yml")),
      config: File.read(File.join(dir, ".git/config")),
      licenses: licenses,
      submodules: submodules
    }
  end

  def assert_repo_state_equal(expected, actual)
    expected.each do |key, val|
      assert_equal val, actual[key], "Repository state mismatch for #{key}"
    end
  end

  def assert_no_temp_backups
    leftovers = Dir.glob(File.join(@tmp_dir, "add-grammar.*"))
    assert_empty leftovers, "Expected no leftover temp backup directories, found: #{leftovers.inspect}"
  end
end
