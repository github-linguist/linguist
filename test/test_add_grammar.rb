require_relative "./helper"
require "fileutils"
require "open3"
require "tmpdir"

class TestAddGrammar < Minitest::Test
  ROOT = File.expand_path("../..", __FILE__)

  def setup
    @tmp = Dir.mktmpdir("linguist_add_grammar_test")
    @remotes = File.join(@tmp, "remotes")
    @bin = File.join(@tmp, "bin")
    @repo = File.join(@tmp, "repo")
    @docker_log = File.join(@tmp, "docker.log")
    FileUtils.mkdir_p([@remotes, @bin, File.join(@repo, "script"), File.join(@repo, "vendor/licenses")])

    @git_env = {
      "GIT_CONFIG_COUNT" => "2",
      "GIT_CONFIG_KEY_0" => "protocol.file.allow",
      "GIT_CONFIG_VALUE_0" => "always",
      "GIT_CONFIG_KEY_1" => "url.file://#{@remotes}/.insteadOf",
      "GIT_CONFIG_VALUE_1" => "https://github.com/"
    }

    create_remote("owner/old-grammar")
    create_remote("owner/other-grammar")
    create_remote("owner/new-grammar")

    write_exec(File.join(@bin, "docker"), <<~SH)
      #!/bin/sh
      echo called >> "#{@docker_log}"
    SH
    write_exec(File.join(@bin, "bundle"), "#!/bin/sh\nexit 0\n")

    git(@repo, "init", "-q")
    git(@repo, "config", "user.name", "Test User")
    git(@repo, "config", "user.email", "test@example.com")
    git(@repo, "config", "--local", "commit.gpgsign", "false")
    %w[add-grammar normalise-url sort-submodules].each do |name|
      dest = File.join(@repo, "script", name)
      FileUtils.cp(File.join(ROOT, "script", name), dest)
      File.chmod(0o755, dest)
    end
    write_exec(File.join(@repo, "script/list-grammars"), "#!/bin/sh\nexit 0\n")
    write_exec(File.join(@repo, "script/grammar-compiler"), <<~SH)
      #!/bin/sh
      set -e
      if [ "$1" = "add" ] && [ "${FAIL_ADD:-}" = "1" ]; then
        exit 1
      fi
      if [ "$1" = "add" ] && [ -n "${SIGNAL_PID_FILE:-}" ]; then
        echo $$ > "$SIGNAL_PID_FILE"
        sleep 10
      fi
    SH
    File.write(File.join(@repo, "grammars.yml"), "vendor/grammars/old-grammar:\n- source.old\n")
    File.write(File.join(@repo, "vendor/licenses/config.yml"), "allowed: [mit]\n")
    git(@repo, "submodule", "add", "-q", "https://github.com/owner/old-grammar.git", "vendor/grammars/old-grammar")
    git(@repo, "submodule", "add", "-q", "https://github.com/owner/other-grammar.git", "vendor/grammars/other-grammar")
    git(@repo, "add", ".")
    git(@repo, "commit", "-qm", "Initial commit")
  end

  def teardown
    FileUtils.rm_rf(@tmp)
  end

  def test_invalid_options
    _, stderr, status = run_script("--bogus", "owner/new-grammar")
    assert_equal 2, status.exitstatus
    assert_includes stderr, 'invalid option: "--bogus"'

    _, _, status = run_script("--replace")
    assert_equal 2, status.exitstatus

    _, _, status = run_script("--replace=", "owner/new-grammar")
    assert_equal 2, status.exitstatus
    refute File.exist?(@docker_log)
  end

  def test_quiet_flag_allows_following_url
    stdout, _, status = run_script("-q", "owner/new-grammar")
    assert status.success?, stdout
    assert_equal "", stdout
    assert Dir.exist?(File.join(@repo, "vendor/grammars/new-grammar"))
  end

  def test_local_checks_run_before_docker
    stdout, _, status = run_script("--replace", "missing-mod", "owner/new-grammar")
    refute status.success?
    assert_includes stdout, "Submodule 'missing-mod' does not exist."
    refute File.exist?(@docker_log)

    stdout, _, status = run_script("owner/old-grammar")
    refute status.success?
    assert_includes stdout, "already exists"
    refute File.exist?(@docker_log)

    stdout, _, status = run_script("--replace", "old-grammar", "owner/other-grammar")
    refute status.success?
    assert_includes stdout, "already exists and is not 'vendor/grammars/old-grammar'"
    refute File.exist?(@docker_log)
    assert_equal "", git(@repo, "status", "--short")
  end

  def test_unreachable_remote_leaves_repo_untouched
    _, stderr, status = run_script("--replace", "old-grammar", "owner/does-not-exist")
    refute status.success?
    refute_empty stderr
    assert_equal "", git(@repo, "status", "--short")
    assert File.exist?(File.join(@repo, "vendor/grammars/old-grammar/.git"))
  end

  def test_failed_add_removes_new_submodule_and_preserves_dirty_license_config
    license_cfg = File.join(@repo, "vendor/licenses/config.yml")
    File.write(license_cfg, "allowed: [mit, isc]\n")

    stdout, _, status = run_script("owner/new-grammar", extra_env: { "FAIL_ADD" => "1" })
    refute status.success?
    assert_includes stdout, "Check git status for any remaining changes."
    refute File.exist?(File.join(@repo, "vendor/grammars/new-grammar"))
    refute File.exist?(File.join(@repo, ".git/modules/vendor/grammars/new-grammar"))
    refute_includes File.read(File.join(@repo, ".gitmodules")), "new-grammar"
    assert_equal " M vendor/licenses/config.yml\n", git(@repo, "status", "--short")
  end

  def test_interrupted_add_removes_new_submodule
    pid_file = File.join(@tmp, "compiler.pid")
    env = @git_env.merge("PATH" => "#{@bin}:#{ENV['PATH']}", "SIGNAL_PID_FILE" => pid_file)
    pid = spawn(env, script_shell, "script/add-grammar", "owner/new-grammar", chdir: @repo, out: File::NULL, err: File::NULL, pgroup: true)
    deadline = Time.now + 5
    sleep 0.05 until File.exist?(pid_file) || Time.now > deadline
    assert File.exist?(pid_file), "grammar-compiler did not start in time"
    Process.kill("INT", -pid)
    _, status = Process.wait2(pid)

    assert_equal 130, status.exitstatus
    refute File.exist?(File.join(@repo, "vendor/grammars/new-grammar"))
    refute File.exist?(File.join(@repo, ".git/modules/vendor/grammars/new-grammar"))
    assert_equal "", git(@repo, "status", "--short")
  end

  def test_failed_replace_cleans_new_submodule_and_prints_restore_hint
    stdout, _, status = run_script("--replace", "old-grammar/", "owner/new-grammar", extra_env: { "FAIL_ADD" => "1" })
    refute status.success?
    refute File.exist?(File.join(@repo, "vendor/grammars/new-grammar"))
    assert_includes stdout, "git reset HEAD -- .gitmodules grammars.yml 'vendor/grammars/old-grammar'"
    assert_includes stdout, "git checkout -- .gitmodules grammars.yml 'vendor/grammars/old-grammar'"
    assert_includes stdout, "git submodule update --init 'vendor/grammars/old-grammar'"
  end

  def test_replace_uninitialized_submodule_succeeds
    clone = File.join(@tmp, "clone")
    git(@tmp, "clone", "-q", @repo, clone)
    stdout, stderr, status = run_script("--replace", "old-grammar", "owner/new-grammar", chdir: clone)
    assert status.success?, "#{stdout}\n#{stderr}"
    refute File.exist?(File.join(clone, "vendor/grammars/old-grammar"))
    assert Dir.exist?(File.join(clone, "vendor/grammars/new-grammar"))
  end

  private

  def script_shell
    ENV["TEST_SHELL"] || "/bin/sh"
  end

  def run_script(*args, chdir: @repo, extra_env: {})
    env = @git_env.merge("PATH" => "#{@bin}:#{ENV['PATH']}").merge(extra_env)
    Open3.capture3(env, script_shell, "script/add-grammar", *args, chdir: chdir)
  end

  def create_remote(name)
    dir = File.join(@remotes, "#{name}.git")
    FileUtils.mkdir_p(dir)
    git(dir, "init", "-q")
    git(dir, "config", "user.name", "Test User")
    git(dir, "config", "user.email", "test@example.com")
    git(dir, "config", "--local", "commit.gpgsign", "false")
    File.write(File.join(dir, "grammar.tmLanguage"), "grammar\n")
    git(dir, "add", ".")
    git(dir, "commit", "-qm", "Initial commit")
  end

  def write_exec(path, content)
    File.write(path, content)
    File.chmod(0o755, path)
  end

  def git(dir, *args)
    out, err, status = Open3.capture3(@git_env, "git", *args, chdir: dir)
    raise "git #{args.join(' ')} failed: #{err}" unless status.success?
    out
  end
end
