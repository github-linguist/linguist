# Releasing

This is the procedure for making a new release of Linguist. The entire process needs to be performed by a member of GitHub staff.

1. Create a branch for the release: `git checkout -b release-vxx.xx.xx`
2. Make sure your local dependencies are up to date: `rm Gemfile.lock && script/bootstrap`
3. If anything in `tools/grammars/` has changed since the last release, rebuild and push the grammar compiler Docker image so the following steps use it:
    1. log in to the GitHub Container Registry with a personal access token with the `write:packages` scope: `docker login ghcr.io`
    2. build and push the image: `tools/grammars/docker/build --push`
4. If the grammar submodules have not been updated recently, update them: `git submodule update --remote`.
   If any submodules are updated:
    1. update the `grammars.yml`: `script/grammar-compiler update -f`
    2. confirm the updated grammars still compile and no new errors have been introduced and none have gone missing: `bundle exec rake check_grammars`
    3. verify and fix any problems identified above
    4. commit all changes: `git commit -a`
    5. update the license cache: `bundle exec licensed cache -c vendor/licenses/config.yml`
    6. double check no license problems found: `bundle exec licensed status -c vendor/licenses/config.yml`
    7. verify and fix any problems identified above
    8. commit all changes: `git commit -a`
5. Ensure that samples are updated: `bundle exec rake samples`
6. Ensure that tests are green: `bundle exec rake test`
7. Build a test gem `GEM_VERSION=$(git describe --tags 2>/dev/null | sed 's/-/./g' | sed 's/v//') bundle exec rake build_gem`
8. Test the test gem:
   1. Bump the Gemfile and Gemfile.lock versions for an app which relies on this gem
   2. Install the new gem locally
   3. Test behavior locally, branch deploy, whatever needs to happen
9. Bump gem version in `lib/linguist/VERSION`, [like this](https://github.com/github/linguist/commit/3212355400974ce5f7873a71eb8b85b1c5f4a6d2).
10. Make a PR to `github/linguist`, [like this](https://github.com/github/linguist/pull/5084).
11. Build a local gem: `bundle exec rake build_gem`
12. Merge the `github/linguist` PR
13. Tag and push: `git tag vx.xx.xx; git push --tags`
14. Create a GitHub release with the pushed tag (https://github.com/github/linguist/releases/new) and populate it using the "Generate release notes" button.
15. Build a grammars tarball (`./script/build-grammars-tarball`) and attach it to the GitHub release
16. Push to rubygems.pkg.github.com -- `gem push --key github --host https://rubygems.pkg.github.com/github github-linguist-3.0.0.gem && gem push --key github --host https://rubygems.pkg.github.com/github-linguist github-linguist-3.0.0.gem`. See [Working with the RubyGems registry][gpr] for more details.
17. Push to rubygems.org -- `gem push github-linguist-3.0.0.gem`
18. Update and deploy the following repositories to use the new gem in production:
    - `github/github` - if backporting, label for backporting to the latest version of GitHub Enterprise Server only.
    - `github/treelights` - this only needs the Linguist version updated to pull the compiled grammars from the Linguist release. If backporting, label for backporting to the latest version of GitHub Enterprise Server only.

    Note: syntax highlighting changes won't take effect until the updated `github/treelights` repo has been deployed.

[gpr]: https://docs.github.com/en/packages/working-with-a-github-packages-registry/working-with-the-rubygems-registry

## Publishing the Docker image manually

The [Publish Docker image workflow](https://github.com/github-linguist/linguist/actions/workflows/publish_docker_image.yml) publishes the release tag and `latest` to `ghcr.io/github-linguist/linguist`. If publishing fails, build from a local checkout of the release tag without initializing submodules. The Dockerfile installs the released gem from RubyGems, so ensure the gem is available there first.

Authenticate to `ghcr.io` with a personal access token (classic) with `write:packages` and write access to the package. Authorize the token for organization SSO if required:

```bash
docker login ghcr.io -u YOUR_GITHUB_USERNAME
```

In a fresh clone or worktree checked out at the release tag, run:

```bash
docker buildx build --platform linux/amd64 \
  --build-arg LINGUIST_VERSION=v9.8.0 \
  --label org.opencontainers.image.source=https://github.com/github-linguist/linguist \
  --tag ghcr.io/github-linguist/linguist:v9.8.0 \
  --tag ghcr.io/github-linguist/linguist:latest \
  --push .
docker run --rm --pull always --platform linux/amd64 ghcr.io/github-linguist/linguist:v9.8.0 github-linguist --version
```

Replace `v9.8.0` with the release being published. Update `latest` only for the current stable release. This publishes the image without the workflow's GitHub artifact attestation. Re-running an old failed workflow uses its original workflow definition, not subsequent fixes on `main`.
