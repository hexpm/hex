# CHANGELOG

## v2.9.0-dev

### Enhancements

* Record the source repository, revision and directory in public packages built with `mix hex.build` and `mix hex.publish` so Hex.pm can resolve relative links and images

### Bug fixes

* Redirect a POST request as a GET without its body when the API answers with a 301, 302 or 303, so on those responses the redirect target doesn't receive the key that `mix hex.organization auth --key` sends

## v2.8.0 (2026-12-07)

### Backwards incompatible changes

* Require a mirror of Hex.pm to serve the `keys/intermediate` and `keys/signing` files and to pass on the `x-hex-freshness` response header. Hex needs them to verify the Hex.pm registry with the new registry signing scheme, so existing mirrors may not work until they are updated

### Enhancements

* Exit `mix hex.info PACKAGE [VERSION]` with status 2 when the package or release doesn't exist, so scripts can tell it apart from other errors, which still exit with status 1
* Add `--root-key PATH` to `mix hex.repo add` and `mix hex.repo set`. The registry of a repository with root keys is verified with the repository's key lists, which the root keys sign
* Add `--root-threshold N` to `mix hex.repo add` and `mix hex.repo set`, the number of the repository's root keys that have to sign its intermediate key list
* Verify the Hex.pm registry with the three Hex.pm root keys, two of which have to sign, and the key lists they sign, instead of the single RSA public key. A hexpm repository that was given a key with `mix hex.repo set hexpm --public-key` or `--root-key` keeps being verified with that key. The cached registry of Hex.pm is fetched again once after the upgrade, so the first run needs a connection

### Bug fixes

* Stop sending the API key, repository key, netrc credentials and one-time password when an API, repository or mirror redirects to a different scheme, host or port
* Send the update check without credentials, so a key that Hex.pm rejects can't make it fail
* Stop storing the token that `mix hex.repo add --fetch-public-key` exchanges, and stop sending the user session and Workload Identity token when it fetches the public key
* Fix fetching packages failing with "Failed to exchange API key for OAuth token" when you are authenticated with `mix hex.user auth` and the config still holds a key for the hexpm repository from Hex 2.2 or earlier
* Refuse `--auth-key` for the hexpm repository at `https://repo.hex.pm` in `mix hex.repo add` and `mix hex.repo set` while you are authenticated with `mix hex.user auth`
* Remove the key of the hexpm repository on `mix hex.user deauth`
* Fix `mix hex.repo show NAME --public-key` raising for a repository without a public key
* Keep the build tools that `mix.lock` has for a package when `mix deps.update` updates it without a `deps` directory, as dependency update bots do. They were written as `[]` for packages that weren't fetched
* Fix the registry crashing when the check for a new Hex version finishes after the task closed the registry. Tasks such as `mix hex.package fetch` could fail, and failed repeatedly in CI with an empty Hex home directory
* Fix a command waiting 60 seconds and exiting with a timeout when a registry file isn't gzip data, such as an error page from a proxy
* Stop using registry entries that were cached with `HEX_UNSAFE_REGISTRY` or `HEX_NO_VERIFY_REPO_ORIGIN` set once the check is enabled again

### Security fixes

* Open files and URLs on Windows, and under WSL without `xdg-open`, with `rundll32 url.dll,FileProtocolHandler` instead of `cmd /c start`. A URL from the API server could run commands through `cmd` when fetching dependencies started an organization authentication and when `mix hex.publish` opened the approval URL of a staged release ([GHSA-32v6-xv6r-7w2f](https://github.com/hexpm/hex/security/advisories/GHSA-32v6-xv6r-7w2f), CVE-2026-141260)
* Open the browser on Windows with `rundll32 url.dll,FileProtocolHandler` instead of `cmd /c start` in `mix hex.user auth` and when a command such as `mix hex.publish` asks to authenticate. A verification URL from the API server could run commands through `cmd` ([GHSA-f4x4-qhcf-rrwh](https://github.com/hexpm/hex_core/security/advisories/GHSA-f4x4-qhcf-rrwh), CVE-2026-141137)

## v2.7.0 (2026-11-06)

### Enhancements

* Support staged publishing on hex.pm. When the API key or workload identity that `mix hex.publish` uses requires approval, hex.pm stages the package and docs instead of publishing them. `mix hex.publish` prints the approval URL, the expiry time and the SHA-256 checksum of each staged file. With the new `--wait` option it opens the approval URL and waits for approval, and fails if the release is rejected or expires
* Create a new package owned by the organization you choose at the `mix hex.publish` owner prompt, also when its staged release is approved after the command has exited. Before, the package stayed yours if transferring it to the organization failed
* Add `--check-unused-ignores` option to `mix hex.audit` to fail when an `ignore_advisories` or `ignore_retirements` entry doesn't match anything in `mix.lock`

### Bug fixes

* Retry GET requests that time out, such as registry and tarball fetches, up to two times instead of failing the command

## v2.6.0 (2026-10-23)

### Backwards incompatible changes

* Require `--key` in `mix hex.organization auth ORGANIZATION`. For development authenticate with `mix hex.user auth`, which gives access to all your organizations. For CI generate an organization key with `mix hex.organization key ORGANIZATION generate` and pass it with `--key`
* Exchange the key given to `mix hex.organization auth ORGANIZATION --key KEY` for a short-lived token and store only the token. Hex uses the token for about 25 minutes and doesn't refresh it, so in CI run the command right before fetching dependencies
* Stop authenticating to organization repositories with keys that earlier Hex versions stored in `~/.hex/hex.config`. Authenticate again with `mix hex.user auth` or `mix hex.organization auth ORGANIZATION --key KEY`. `mix hex.repo add` and `mix hex.repo set` refuse `--auth-key` for an organization repository
* Stop authenticating to organization repositories with `HEX_REPOS_KEY` or a key set with `mix hex.repo set hexpm --auth-key`. Use `mix hex.organization auth ORGANIZATION --key KEY` instead. `HEX_REPOS_KEY` still authenticates to the hexpm repository and to mirrors set with `HEX_TRUSTED_MIRROR`
* Fetch packages from organization repositories on hex.pm from the hexpm repository's URL, `https://repo.hex.pm` by default, when a mirror is set with `HEX_MIRROR`, and through the mirror when it's set with `HEX_TRUSTED_MIRROR`. Before, where they were fetched from depended on whether the organization was in `~/.hex/hex.config` when the command started
* Require OTP 24 or later. Hex 2.4.2 to 2.5.4 can't unpack packages on OTP 22, so Hex 2.4.1 is the last release that works there. Hex 2.5.4 is the last release for OTP 23
* Exclude files created by operating systems, editors and version control, such as `.DS_Store`, `.git`, `*~`, `*.orig` and `*.bak`, at any depth from packages built by `mix hex.build` and `mix hex.publish`, unless a `:files` entry names them without wildcards. Only `.DS_Store` was excluded before. The build and deps directories, the package tarball, the unpack directory and `--output` are always excluded, so `files: ["*"]` no longer packages an earlier build. A `:files` entry without wildcards only matches a file whose name has the same case on disk, including on case-insensitive file systems
* Fail `mix hex.build` and `mix hex.publish` when a directory they read for the package's files contains a file name that isn't valid UTF-8, including when that file wouldn't be packaged
* Stop reading `~/.hex/hex.config` files in the Elixir format that Hex versions before 0.5.0 wrote. When the file can't be read, Hex fails with an error that says to remove it and run `mix hex.user auth`

### Enhancements

* Support Workload Identity, also known as Trusted Publishing, so a GitHub Actions job with the `id-token: write` permission can publish packages and fetch an organization's packages without storing a key. When no `HEX_API_KEY` or other Hex credential is configured, `mix hex.publish` exchanges the job's OIDC token for a short-lived token that can only publish the package. When there's no token from `mix hex.organization auth ORGANIZATION --key KEY` and no `mix hex.user auth` session, fetching an organization's packages exchanges the OIDC token for a short-lived token that can fetch them. Configure the workload identity on hex.pm first. For a public package, configure it on the package or on an organization that owns the package. For a package in an organization's repository, configure it on the organization. An organization's workload identity with the `read` role can fetch its packages, and one with the `write` role can also publish and create packages in its repository and publish the public packages it owns. Requires OTP 27 or later. Workload identities are in beta on hex.pm, and only packages and organizations in the beta can configure them
* Add the `workload_identity_audience` config, overridden by `HEX_WORKLOAD_IDENTITY_AUDIENCE`. It sets the audience of the OIDC token that Workload Identity requests, `hexpm` by default. Hex doesn't request a token when the API advertises a different audience, so an `api_url` other than hex.pm can't obtain a token that other services trusting the job would accept
* Build identical packages from identical project files in `mix hex.build` and `mix hex.publish`. The package no longer depends on whether it's built on macOS or Linux, the file system, the order of files on disk, the umask, the Elixir and OTP versions or VM flags such as `+fnl`, so a package can be rebuilt from its source and its checksum compared. The `build_env` field of the package metadata records the Hex version that built the package, which is the version needed to rebuild it
* Add the `:executables` package option to list the files that are executable in the package, for file systems that don't store execute permissions, such as on Windows. Without it a file is executable when its owner execute permission is set on disk
* Add the `:secret_scan` package option to suppress hex.pm's leaked credential findings for files that deliberately contain secret-like values, such as `secret_scan: [ignore: ["test/fixtures/**"]]`. Earlier Hex versions leave the option out of the package
* Ask once before fetching when an organization that the project's dependencies come from requires two-factor authentication or SSO and the `mix hex.user auth` session doesn't meet the requirement. `mix deps.get` and `mix deps.update` name the organizations and what they require, and on confirmation open hex.pm in the browser to complete it and continue with the organization's packages. Declining continues without them. hex.pm doesn't offer organization SSO yet
* Add `--policy` and `--policy-overrides` options to `mix hex.audit` to audit locked dependencies against the active dependency policy. `--policy` applies the policy's advisory severity threshold, retirement reasons and overrides, and fails only for findings the policy rejects. `--policy-overrides` only applies the policy's overrides. Neither checks the cooldown. Findings the policy accepts are listed in their own sections and don't fail the audit. Locked packages matched by a DENY override are listed under "Denied:" and fail the audit, and `ignore_advisories` and `ignore_retirements` don't apply to them
* Don't warn in `mix deps.get` and `mix deps.update` about advisories and retirements of releases that an override in the active policy accepts
* Support policy overrides that accept a specific advisory, retirement reason or the cooldown for a package in dependency resolution, while the policy's other checks still apply. Overrides can have a comment. Advisory and retirement overrides also apply to `mix hex.audit --policy` and `--policy-overrides`, which print an override's comment next to the finding it accepts. `mix hex.policy show` lists overrides with their comments. Overrides with an action this Hex version doesn't know are ignored with a warning. Create them in the policy editor on hex.pm
* Add the `policy_enforce_lock` config. When it's enabled and a policy is active, `mix deps.get` and `mix deps.update` fail if a Hex package in `mix.lock` is rejected by the policy, using the same check as `mix hex.audit --policy`. Findings acknowledged with `ignore_advisories` or `ignore_retirements` pass, and a package matched by a DENY override fails until the policy changes. Configure it in the `mix.exs` `:hex` block, with the `HEX_POLICY_ENFORCE_LOCK` environment variable, or with `mix hex.config`
* End the errors caused by the active dependency policy with how to run without it (`HEX_POLICY= mix deps.get`). This covers an invalid policy configuration, a policy that can't be fetched or loaded, a resolution failure where the policy hid versions, and the `policy_enforce_lock` check, which also names `HEX_POLICY_ENFORCE_LOCK` to skip only that check
* Add `--format sarif` and `--output PATH` options to `mix hex.audit` to render the audit result as a SARIF v2.1.0 document that can be uploaded to GitHub code scanning and other SARIF consumers. Each finding points at the dependency's `mix.lock` entry, including when a package is locked from two repositories, and packages denied by the policy are reported under the `HEX0006` rule. Findings acknowledged with `ignore_advisories` or `ignore_retirements` are left out, and so are findings the active policy accepts when run with `--policy` or `--policy-overrides`, so GitHub code scanning closes their alerts as fixed. Requires OTP 27 or later
* Print warnings to standard error instead of standard output, so machine-readable output such as `mix hex.outdated --json` isn't mixed with them. Warning-colored lines that are part of a command's regular output, such as retirement notices in `mix hex.info` and the `mix deps.get` dependency listing, remain on standard output
* Link packages from organization repositories to their own diffs on hex.pm in `mix hex.outdated`. Earlier versions linked them as public packages, which showed a public package with the same name or failed. Packages from other repositories are no longer linked
* Stop listing unchanged dependencies after `mix deps.get` and `mix deps.update` resolve dependencies. Unchanged dependencies that are retired or have security advisories are still listed under "Unchanged:"
* Fail with an error that names the package and where the requirement comes from when a requirement in `mix.exs` or `mix.lock` can never be satisfied, such as `~> 1.0 and >= 2.0.0`. When a package release in the registry has such a requirement, warn and resolve with another release of the package
* Speed up `mix deps.get` and `mix deps.update` and lower their memory use when fetching large packages. `http_concurrency` now limits how many packages are downloaded at a time, and registry files are fetched with four times that limit, 32 by default
* Speed up resolving dependencies in `mix deps.get` and `mix deps.update`, especially in projects with many dependencies and when the registry hasn't changed. The registry cache is now `cache.bin` in the Hex cache directory. The first run reads the `cache.ets` of earlier Hex versions and leaves it in place for them

### Bug fixes

* Refresh the `mix hex.user auth` session and retry the request when hex.pm rejects its access token, for example after it was revoked. When hex.pm rejects a short-lived Workload Identity token, exchange the OIDC token again. When it rejects a token from `mix hex.organization auth ORGANIZATION --key KEY`, use the session or Workload Identity instead. When the session can't be refreshed, use a session that another command stored in the meantime before asking to authenticate again. Hex didn't recognize hex.pm's response to a rejected token, so requests failed until the token expired
* Don't send the hex.pm session from `mix hex.user auth` to repositories added with `mix hex.repo add`. Since Hex 2.5.0 Hex sent it to them, and requests to a repository that authenticates with `~/.netrc` credentials failed with 401 because the credentials were no longer sent
* Warn in `mix hex.user deauth` when the hex.pm session couldn't be revoked
* Keep the current session when `mix hex.user auth` is denied, times out or is interrupted. The stored credentials were removed before the new authentication started
* Write `~/.hex/hex.config`, which holds API keys and OAuth tokens, readable only by the current user, and restrict the `~/.hex` directory to the current user. The file was written with the default permissions, which on most systems let other local users read it
* Upload docs once in `mix hex.publish` when hex.pm asks for a two-factor authentication code. The docs were uploaded, and their upload progress printed, both before and after the code was entered
* Only look up the authenticated user's organizations in `mix hex.publish` when the owner prompt can be shown, that is when publishing a new public package without `--yes`. Publishing with a key that can't read the user, such as a workload identity token, no longer prints an error
* Resolve dependencies with requirements that chain more than two conditions with `and`, use two bounds in the same direction or `==` inside `and`, or combine two pessimistic ranges, such as `>= 1.0.0 and >= 1.2.0` or `~> 1.0.0 and ~> 1.0`. They crashed with `FunctionClauseError` or were rejected, though hex.pm accepts them
* Stop writing `any` to `mix.lock` as the requirement of a dependency whose requirement allows every version, such as `>= 0.0.0-0`. `mix deps.get` failed to read it with `Version.InvalidRequirementError`
* Only say `(using cache instead)` when a package or policy fails to fetch from the registry and a cached copy exists. Without a cached copy the message claimed a fallback that didn't happen
* Reject `mix hex.publish --revert VERSION --dry-run` instead of reverting the release. `--dry-run` was ignored by `--revert`, so the package or docs were deleted from the repository
* Keep the existing dependency in `deps` when its new version fails to unpack or doesn't match the checksums in the registry
* Reuse cached registry and policy files in `mix deps.get` and `mix deps.update` when they haven't changed in the repository. Since Hex 2.1.0 every registry file was downloaded in full on each run, even when it was already cached
* Skip HTTPS certificate verification when the `unsafe_https` config or the `HEX_UNSAFE_HTTPS` environment variable is set. Since Hex 2.3.0 the setting had no effect and certificates were always verified
* Print the package version in the error raised when resolved Hex packages give the same dependency different OTP application names. Since Hex 0.21.3 the error showed a literal `{version}` instead
* Resolve dependencies after compiling in the same command, such as `mix do compile + deps.get`, on Elixir 1.15 and later. Since Hex 2.4.1 this raised `UndefinedFunctionError` for `Hex.Stdlib.ensure_application!/1`
* Fail `mix hex.audit` when the registry entry for a locked package version can't be fetched, and with `--policy` or `--policy-overrides` when the active policy can't be fetched. Without a cached copy of the entry the audit reported "No retired or security advisory packages found" and exited with 0 without checking the package. With a cached copy it audited against the cache, which can miss advisories and policy changes made since. Set `HEX_OFFLINE=1` to audit against the cache. `mix deps.get` and `mix deps.update` still use the cache when a fetch fails

### Deprecations

* Warn when the key given to `mix hex.organization auth ORGANIZATION --key KEY` is owned by a user account instead of the organization. hex.pm stops accepting user keys with repository permissions on 21 January 2027, whatever Hex version you run. Use `mix hex.user auth` for development and an organization key from `mix hex.organization key ORGANIZATION generate` for CI

## v2.5.4 (2026-10-20)

### Security fixes

* Stop trusting the emSign ECC Root CA - G3, emSign Root CA - C1 and emSign ECC Root CA - C3 root certificates, which Mozilla removed from its root store. The private keys of eight eMudhra intermediate CAs that chain to emSign ECC Root CA - G3 were compromised, so whoever holds them could impersonate the HTTPS servers Hex connects to ([eMudhra intermediate CA compromise](https://emudhra.we-have-a-problem.com))

## v2.5.3 (2026-10-14)

### Bug fixes

* Percent-encode package names, versions and other values in the URLs of API and repository requests, so a `/`, `?`, `#` or `..` in a value can't change the request path

### Security fixes

* Fix unpacking a package or docs tarball that contains a GNU sparse file in `mix deps.get`, `mix hex.package fetch --unpack`, `mix hex.docs fetch` and `mix hex.docs offline`. A sparse file that ends in a hole made the task loop forever, and a sparse hole that crosses a 64 KiB boundary in the file made it fail ([GHSA-phm5-m6cj-5382](https://github.com/erlang/otp/security/advisories/GHSA-phm5-m6cj-5382), CVE-2026-96596)

## v2.5.2 (2026-10-12)

### Bug fixes

* Fail with the download error instead of crashing in `mix hex.package fetch` when the version isn't in the registry but a copy of it is cached
* Fetch the docs of organization packages in `mix.lock` with `mix hex.docs fetch`. They were requested from an organization named after the repository, such as `hexpm:myorg`, and never found. Packages from other repositories are skipped with a warning
* Reject package and organization names that hex.pm doesn't accept and invalid versions in `mix hex.docs`. A version such as `1.0.0/../../x` on the command line or in `mix.lock` made `mix hex.docs fetch` write docs outside the docs directory

### Security fixes

* Trust only the CA certificates in `cacerts_path` (`HEX_CACERTS_PATH`) when it's set. Hex also accepted a server certificate chain that led to a CA in its bundled store, so every bundled CA could still authenticate Hex's servers ([GHSA-rw8q-hg7m-cxgr](https://github.com/hexpm/hex/security/advisories/GHSA-rw8q-hg7m-cxgr), CVE-2026-103503)
* Don't trust copies of CA certificates sent by the server. Hex accepted a server-sent certificate with the same public key as a CA in the CA store in place of that CA, so a server could send a copy of an expired CA certificate with a later expiry date ([GHSA-rw8q-hg7m-cxgr](https://github.com/hexpm/hex/security/advisories/GHSA-rw8q-hg7m-cxgr), CVE-2026-103503)
* Verify the registry checksum of the package tarball that `mix hex.package fetch PACKAGE VERSION --output -` writes to standard output, so a mirror can't substitute the package, and print the command's messages to standard error, so standard output only carries the tarball. Error responses and warnings from the mirror were printed to standard output before the tarball. With `--output DIR` the tarball is no longer written when its checksum doesn't match ([GHSA-98jr-23pm-vj7c](https://github.com/hexpm/hex/security/advisories/GHSA-98jr-23pm-vj7c), CVE-2026-105280)
* Keep applying the release-age cooldown to a package when its locked release is retired. Retiring a release takes the same package owner permission as publishing one, so retiring the locked release let a new release skip the cooldown. A locked release with a security advisory still lifts the cooldown for its package and for the direct dependencies of the locked release. When newer versions of a retired locked release are filtered by the cooldown, `mix deps.get` and `mix deps.update` say that the locked release is retired and show the command to update without the cooldown, and `mix hex.outdated` marks the update with `(cooldown)` and no longer exits with a non-zero status for it ([GHSA-pqhp-5x9x-69h7](https://github.com/hexpm/hex/security/advisories/GHSA-pqhp-5x9x-69h7), CVE-2026-105668)
* Only lift the release-age cooldown for a locked package in the repository it's locked from. A locked package also lifted the cooldown for packages with the same name in other repositories, such as an organization repository and hexpm ([GHSA-pqhp-5x9x-69h7](https://github.com/hexpm/hex/security/advisories/GHSA-pqhp-5x9x-69h7), CVE-2026-105668)
* Stop downloading a registry file, package, docs tarball or other file from a repository or mirror once it's larger than 16 MiB, including after decompressing a gzip-encoded response. A package mirror could make Hex use any amount of memory or disk before the registry signature or package checksum was checked. Responses with a status other than 200 are limited the same way on OTP 27.3.4.17, 28.5.0.6, 29.0.6, 29.1 or later when they have a `Content-Length` header or chunked encoding, and are otherwise still read in full ([GHSA-gf42-pg2f-63jp](https://github.com/hexpm/hex/security/advisories/GHSA-gf42-pg2f-63jp), CVE-2026-96618)
* Stop decompressing a gzip-encoded API response once it's larger than 64 MiB. A small response could make Hex use any amount of memory ([GHSA-gf42-pg2f-63jp](https://github.com/hexpm/hex/security/advisories/GHSA-gf42-pg2f-63jp), CVE-2026-96618)
* Check a package against the registry checksum before writing it to the package cache and before unpacking a cached copy, including in offline mode and when fetching the package fails. A cached package that doesn't match the registry is removed instead of being unpacked ([GHSA-gf42-pg2f-63jp](https://github.com/hexpm/hex/security/advisories/GHSA-gf42-pg2f-63jp), CVE-2026-96618)
* Apply the 16 MiB compressed and 128 MiB uncompressed size limits for docs to `mix hex.docs fetch` and `mix hex.docs offline` ([GHSA-gf42-pg2f-63jp](https://github.com/hexpm/hex/security/advisories/GHSA-gf42-pg2f-63jp), CVE-2026-96618)
* Stop decompressing a registry file once its contents are larger than 16 MiB, before its signature is checked, and reject compressed Erlang terms in API responses. A mirror could send a small registry file, and an API server a small response, that decompressed to any size ([GHSA-7c4r-cgf9-9jmq](https://github.com/hexpm/hex_core/security/advisories/GHSA-7c4r-cgf9-9jmq), CVE-2026-105274)
* Skip package releases that give a dependency an application name other than a letter followed by letters, digits, `_` and `-`, such as `../name`, and warn about them when resolving dependencies. Resolution fails if no other release of the package fits the requirements. Hex used the application name as the dependency's directory, so such a release could make `mix deps.get` delete and replace a directory outside `deps/` ([GHSA-2vjj-c5hr-6xc3](https://github.com/hexpm/hex/security/advisories/GHSA-2vjj-c5hr-6xc3), CVE-2026-96612)
* Escape terminal control characters in text from hex.pm and the registry before printing it, such as package descriptions and links, retirement messages, security advisories, search results and error messages. A package publisher could otherwise send escape sequences that clear the screen, rewrite earlier output or set the clipboard in terminals that support it. A dependency in the registry whose package or repository name isn't a valid name is now rejected ([GHSA-fpmj-3cxg-p766](https://github.com/hexpm/hex/security/advisories/GHSA-fpmj-3cxg-p766), CVE-2026-81856)

## v2.5.1 (2026-07-09)

### Enhancements

* Add `ignore_advisories` and `ignore_retirements` configs to acknowledge security advisories and package retirements. Configure them in the `mix.exs` `:hex` block (`ignore_advisories: ["CVE-2026-32686"]`, `ignore_retirements: [:decimal, phoenix: "1.0.0"]`) or with the `HEX_IGNORE_ADVISORIES` and `HEX_IGNORE_RETIREMENTS` environment variables. An advisory can be ignored by any of its aliased identifiers (for example the GHSA alias of a CVE). `mix hex.audit` lists ignored findings in separate sections without failing and warns about entries that no longer match anything, and `mix deps.get`/`mix deps.update` stop warning about ignored findings
* List each package override with its requirement and allow/deny status in `mix hex.policy show` instead of only an override count. `mix hex.policy` without a subcommand now prints usage instead of defaulting to `show`

### Bug fixes

* Remove regexes from compiled code. Compiled regex patterns are not portable across OTP versions, so the precompiled archive could crash with `:re.import/1 is undefined` when built and run on different OTP versions

## v2.5.0 (2026-06-28)

### Enhancements

* Add organization-defined dependency policies that filter the package versions available during dependency resolution. An organization publishes a named policy through its repository, and a project opts into one with the `policy` config (`HEX_POLICY`, `[org: "ORG", name: "NAME"]` in the `mix.exs` `:hex` block, or `mix hex.config`). A policy constrains one or more repositories — typically the organization's own repo and `hexpm` — and for each can block releases that:

    * carry a security advisory at or above a minimum severity
    * are retired for one of a given set of reasons
    * are newer than a release-age cooldown window

  Per-package allow/deny overrides take precedence over the restriction (an allow also exempts the release, and the most specific match wins), and versions already in `mix.lock` are never filtered. Use `mix hex.policy show` to summarize the active policy and `mix hex.policy why PACKAGE` to see why specific versions are blocked.

* Add a configurable release-age cooldown to dependency resolution that withholds freshly published versions until they reach a minimum age, mitigating supply-chain attacks where a compromised release is pulled into projects before it can be detected and retired. Configure it with the `cooldown` config (`HEX_COOLDOWN`), accepting durations like `7d`, `2w`, or `1mo`, and exempt specific repositories with `cooldown_exclude_repos`. Versions already in `mix.lock`, and locked versions that are retired or carry an advisory, bypass the cooldown so existing projects and security fixes are never held back.
* Warn about packages with known security advisories during `mix deps.get` and `mix deps.update`
* Add `mix hex.search QUERY` to search documentation from the terminal, and move package name search to `mix hex.package search`
* Add `--page` and `--format md` options to `mix hex.docs`
* Support JSON output in `mix hex.outdated`
* Annotate cooldown-held versions in `mix hex.outdated`
* Validate package files in `mix hex.build`
* Accept `LicenseRef-` license identifiers in `mix hex.build`
* Use subdomain URLs (`PACKAGE.hexdocs.pm`) for package docs
* Escape terminal control sequences in server-provided `x-hex-message` headers

### Bug fixes

* Fix a crash when a server responds with an `x-hex-message` header
* Deduplicate aliased security advisories
* Warn when the OAuth session cannot be refreshed instead of silently sending unauthenticated requests

### Deprecations

* Deprecate `mix hex.organization auth ORGANIZATION` without `--key`; authenticate as a user with `mix hex.user auth` instead, or pass a pre-generated organization key with `--key` for CI
* Deprecate authenticating to organization repositories with a stored key; a future release will require `mix hex.user auth` or a short-lived organization token
* Deprecate authenticating to organization repositories with `HEX_REPOS_KEY`; authenticate per organization with `mix hex.organization auth ORGANIZATION --key KEY` (`HEX_REPOS_KEY` continues to authenticate the base hexpm repository and trusted mirrors)

## v2.4.2 (2026-04-30)

### Enhancements

* Add download stats and release dates to `mix hex.info`
* Show `mix hex.package diff` commands in `mix hex.outdated` output
* Update docs published message to indicate docs may not be immediately available

### Bug fixes

* Clean up paths in `mix hex.package diff` output
* Fix organization auth to create user key instead of organization key
* Fix registry cache purging
* Fix `mix deps.get` timing out when fetching private packages in parallel
* Skip auth prompts in `mix deps.get` when only public packages are needed
* Restrict user OAuth fallback to trusted repositories
* Only exchange API keys for OAuth tokens on repositories that opted in

### Security fixes

* Raise on `mix.lock` checksum mismatches instead of silently rewriting them (CVE-2026-32148)

## v2.4.1 (2026-03-24)

### Bug fixes

* Fix OAuth exchange attempted for repos configured before v2.4.0
* Propagate OAuth exchange configuration to organization repos
* Deduplicate OAuth token exchange during parallel package fetching
* Restore Hex code paths after compilation pruning

## v2.4.0 (2026-03-14)

### Enhancements

* Replace password based authentication with OAuth device flow
* Add 2FA support for API write operations
* Use OAuth tokens for hexpm and custom repositories
* Add `--print-url` flag to `mix hex.search`
* Include stdlib packages by default in `mix hex.search`
* Change private docs URLs from *.hexdocs.pm to *.hexorgs.pm
* Improve authentication error handling for package fetching

### Bug fixes

* Fix `--within-requirements` option in `mix hex.outdated`

### Security fixes

* Use safe deserialization for parsing package manifests

## v2.3.2 (2026-02-27)

### Security fixes

* Fix unsafe deserialization of Erlang terms in API responses (CVE-2026-21619)

## v2.3.1 (2025-10-26)

### Bug fixes

* Fix repository name verification for organizations and custom repositories

## v2.3.0 (2025-10-26)

### Enhancements

* Update `mix hex.search` task with full-text documentation search across all your dependencies
* Add `:only` column and filtering to `mix hex.outdated`
* Improve registry verification error messages
* Improve caching of packages across multiple repos
* Add HTTP request debug logging with `MIX_DEBUG=1`
* Prevent publishing packages with `:in_umbrella` dependencies

### Bug fixes

* Handle truthy boolean for `CI` env variable
* Fix `warn_if_outdated` if package name and app name are different
* Allow nested maps for `extra` package metadata

## v2.2.2 (2025-06-27)

### Bug fixes

* `mix hex.publish`: Pass `--no-listeners` to `deps.loadpaths`

## v2.2.1 (2025-05-09)

### Bug fixes

* Precompile Hex for Elixir 1.18 using Elixir 1.18.0

## v2.2.0 (2025-05-09)

### Enhancements

* Add verifications of the registry cache ets table (`~/.cache/hex/cache.ets`)

* Add help when docs download times out

* Support `:warn_if_outdated` in deps

  Let's say you have the following in `mix.exs`:

  ```elixir
  {:ex_doc, ">= 0.0.0", warn_if_outdated: true, only: :dev}
  ```

  and ExDoc is at version v0.37.2 in `mix.lock`, and v0.37.3 was released.

  You will now see:

  ```sh
  $ mix deps.get
  Resolving Hex dependencies...
  Resolution completed in 0.054s
  Unchanged:
    ex_doc 0.37.2
  warning: the following deps are outdated and set "warn_if_outdated: true":

   * ex_doc 0.37.3 is available
  ```

## v2.1.1 (2024-05-22)

### Bug fixes

* Fix overriding Hex packages from non Hex dependencies

## v2.1.0 (2024-05-21)

### Enhancements

* Improve solver error message when collecting conflicting requirements from multiple places. Fixes the "empty" versions error. This is done by including path and git parents of hex packages in the solver.
* Add "(CI)" to `user-agent` HTTP header if environment variable `CI` is set
* Improve message for authentication errors
* Set exit code 1 on `mix hex.organization auth` errors
* Add `--sort` flag `mix hex.outdated`
* Improve error message when trying to publish existing package with permissions
* Consider ex_doc `:output` option when publishing documentation
* Warn on unknown dependency options

### Bug fixes

* Do not close registry server in post_converge. Fixes the "the table identifier does not refer to an existing ETS table" error.
* Revert Mix changes on Hex application stop
* Fix passing requests from umbrella apps to solver
* Handle empty package name in `mix hex.info`

## v2.0.6 (2023-02-06)

### Bug fixes

* Fix application startup when there are configured organizations

## v2.0.5 (2023-02-06)

### Bug fixes

* Fix HTTP authentication for repositories added before v2.0.3

## v2.0.4 (2023-02-02)

### Bug fixes

* Fix trust lookup for organizations

## v2.0.3 (2023-02-01)

### Enhancements

* Remove dependency on `ssh` application
* Add `trusted_mirror_url` config and `HEX_TRUSTED_MIRROR_URL` environment variable. When setting either of these the repository authentication key will be included in requests. `mirror_url` config and `HEX_MIRROR_URL` have changed to no longer include the authentication key in requests. This is to ensure secrets are not sent to repository mirrors that are not trusted.

## v2.0.2 (2023-01-30)

### Enhancements

* Remove `hex.install` task

### Bug fixes

* Fixes for upcoming Elixir 1.15.0 release

## v2.0.1 (2023-01-09)

### Enhancements

* Raise when parsing intersected ranges
* Skip unselected optionals during solving

### Bug fixes

* Fix converging of requirements from different sources
* Fix organization owner prompt during publish
* Do not override locked deps

## v2.0.0 (2022-10-30)

### Enhancements

* New version solver with higher performance and better error messages
* Switch to IPv6 if requests fail due to connection errors

### Bug fixes

* Fix browser opening on Windows

## v1.0.1 (2021-12-14)

### Bug fixes

* Fix compatibility with some Elixir and OTP combinations

## v1.0.0 (2021-12-13)

### Enhancements

* Set exit code to 1 when `mix hex.publish` fails
* Validate OSS licenses
* Read authorization credentials from `~/.netrc`
* Error if building package with an `app: false` dependency

### Bug fixes

* Do not error if the organization authorization key could not be verified, this improves handling of API server issues
* Improvements to version solver to prevent scenarios where it takes a long time to find a solution
* Improve error when update checker times out

## v0.21.3 (2021-09-18)

### Enhancements

* Add config `no_short_urls` and env var `HEX_NO_SHORT_URLS` to disable short URL generation
* Mention `mix hex.sponsor` when fetching packages that accept sponsorship
* Add `--key` option to `mix hex.repo show NAME` to print repository key
* Improve output when update check fails
* Print hint if version resolution is slow

### Bug fixes

* Improve version backtracking to fix slow version resolutions and downgrading of dependencies

## v0.21.2 (2021-04-14)

### Enhancements

* Add support for `mix hex.package fetch PACKAGE` (without version)

### Bug fixes

* Gracefully handle missing hex metadata in sponsor task
* Fix building hex registry
* Update ssl opts for host validation on redirect
* Store correct password after confirmation failure

## v0.21.1 (2021-01-15)

### Enhancements

* Warn when using ssl-10.2
* Disable API write operations when using ssl-10.2

## v0.21.0 (2021-01-14)

### Enhancements

* Add `--epub` option to `mix hex.docs offline`
* Add `--replace` option to `mix hex.publish`
* Add locked version to `mix hex.info <package>`
* Clarify publish message around ownership
* Remove reliance on colors for hex.outdated
* Follow XDG Base Directory Specification
* Add link to diffs page in footer of `mix hex.outdated`
* Introduce `latest` branch to install Hex using `mix archive.install git ...`
* Add `--repo` flag to `mix hex.package` task
* Make `mix hex.package diff` more CLI-friendly
* Customize hostname check to allow also wildcard certificates
* Use API for dependency config in mix hex.info
* Do not pass --canonical to docs task
* Always add `*.DS_Store` to `:exclude_patterns`
* Add note about updatable packages to `mix hex.outdated` task
* Use tarball outer checksum to check cache freshness
* Add `--within-requirements` flag to `mix hex.outdated`
* Add `--fetch-public-key FINGERPRINT` to `mix hex.repo add`
* Return non-zero exit when package or release are not found in `mix hex.info`
* Add `no_proxy` configuration
* Add `mix hex.package diff APP VERSION`
* Add `mix hex.sponsor` for listing all dependencies ask for sponsors or support
* Add `mix hex.registry build` for building registries locally

### Bug fixes

* Fix order of organizations displayed on `mix hex.publish`
* Fix stacktrace warning
* Hide `mix hex.install` private task
* Fix `mix hex.repo remove` command doc
* Fix backtracking on single parent
* Do not unpack the tarball on `mix hex.package fetch` unless `--unpack` is passed
* Re-fetch stale cached package if registry checksum changed
* Fix compatibility with OTP 24

## v0.20.6 (2020-10-20)

### Bug fixes

* Fix compatibility with OTP 24

## v0.20.5 (2020-02-05)

### Enhancements

* Add timestamps to entries in registry cache for easier debugging
* Bump registry cache version to invalidate old caches
* Warn if fetching registry without outer checksum

### Bug fixes

* Do not require that the registry supports outer checksums
* Missing outer checksum is not a mismatch, this will fix "out of date" errors when the manifest is newer than the lockfile

## v0.20.4 (2020-02-04)

### Bug fixes

* Fix tarball file extraction through symlinks

## v0.20.3 (2020-02-03)

### Enhancements

* Fetch the latest non-prerelease version of a package in `mix hex.docs `

### Bug fixes

* Correctly handle old manifest files without crashing

## v0.20.2 (2020-02-03)

### Enhancements

* Add `--output` option to `mix hex.package fetch` task
* Add `cacerts_path` configuration for custom CA certificate files
* Improve output in `mix hex.publish` to make it more clear to what repository you are publishing
* Explain red colors in hex.outdated

### Bug fixes

* Fix HTTP timeout config
* Do not allow creating empty packages

### Security fixes

* Fix for directory traversal vulnerability for symlinks in tarballs
* Update package checksum to include the entire tarball instead of specific files inside it

## v0.20.1 (2019-06-10)

### Bug fixes

* Do not print transfer message when not transferring

## v0.20.0 (2019-06-09)

### Enhancements

* Add per-project Hex configuration. Configure Hex under the `:hex` key inside your project configuration in `mix.exs`
* Show location of package after running `mix hex.build`
* List all available Hex tasks when running `mix hex`
* List subtasks when running `mix hex`
* Remove tarball if it is invalid to avoid it being as cache in the future
* Show umbrella children `mix.exs` location in `mix hex.outdated`
* Add `mix hex.owner transfer` task
* Show improved error message on invalid configs
* Add `mix hex.package fetch` task
* Add `mix hex.package diff` task

### Bug fixes

* Fix `mirror_url` config
* Fix `api_url` config
* Do no try to remove docs after reverting package – docs are already automatically removed

## v0.19.0 (2019-01-15)

### Enhancements

* Improve output of `mix hex.config`
* Print publisher in `mix hex.info PACKAGE VERSION`
* Add organization flag to dependency config in `mix hex.info PACKAGE`

### Bug fixes

* Don't follow symlinks when adding files to tarballs
* Error with a descriptive msg when building a package with git dependencies
* Improve listing of incompatible package versions when displaying backtrack error message
* Improve resolver performance when it needs to do a lot of backtracking

### Security fixes

* Verify authenticity of registry records. This fixes a vulnerability that would allow a malicious mirror to serve modified versions of Hex packages. A new check has been introduced that requires the latest registry record version, if you are using a repository or mirror that has not been updated yet you can disable this check by setting the environment variable `HEX_NO_VERIFY_REPO_ORIGIN=1`. Further clarification of this issue will come at a later stage.

## v0.18.2 (2018-11-08)

### Enhancements

* Add checks before publishing docs
* Update generated protobuf files for Registry with OTP 21 compatibility
* No longer list tasks in `mix hex` task
* Use hexdocs organization URLs
* Adds `--dry-run` option to publish tasks
* Do not print "Unchanged" dependencies on mix deps.get in green
* Validate hex config keys
* Add `c_src/` and `Makefile` to default package files
* Publish Mix task docs on <https://hexdocs.pm/hex>
* Add recommendation when retiring and require `--message` flag

### Bug fixes

* Use rebar3, not rebar, when guessing build tool
* Fix issue saving write key when resetting local password

## v0.18.1 (2018-07-06)

### Bug fixes

* Fix normalization of repo paths when authenticating organization

## v0.18.0 (2018-07-05)

### API keys

When authenticating with `mix hex.user auth` two API keys are generated instead of single one. One key is unencrypted with read access and the other is encrypted with your local password and has full read/write access to the API. Now commands that don't make any changes will not require a password.

Additionally, we generate a single key that gives access to all your organization repositories, instead of one key for each repository. It also has the added benefit that you don't have to reauthenticate if you are added to a new organization.

We have also added support for keys owned directly by an organization instead of a specific user, these keys can be accessed through `mix hex.organization`. This is useful when generating keys for a CI environment, previously when personal keys were used, a person leaving an organization or revoking the key could negatively affect CI workflow.

### Improvements to continuous integration workflows

The `HEX_API_KEY` environment variable has been introduced to be able run commands that require an authentication without having to authenticate manually with `mix hex.user auth` which has user input prompts. The key set with `HEX_API_KEY` can be generated with `mix hex.user key generate` or `mix hex.organization key ORGANIZATION generate`. It also makes it possible to run commands such as `mix hex.publish` without being prompted for a password.

By passing the `--yes` flag to `mix hex.publish` you can publish your package (together with `HEX_API_KEY`) without any confirmation prompts. This allows you to publish your package as part of your CI build process.

### Ignoring `:maintainers` field

In previous Hex versions we required `:maintainers` key to be present when publishing package. At the same time, on hex.pm we are also showing package owners (controlled by the `mix hex.owner` task). It was confusing to show both maintainers and owners and figure out which really control the package, so we've dropped showing maintainers on hex.pm and the field will no longer be added to package's metadata.

If maintainers field was used to give credit to current and/or past contributors we encourage to mention that in project's README instead.

### Enhancements

* Add `--yes` flag to `hex.publish` for publishing without any confirmation prompts
* Add `HEX_API_KEY` environment variable for setting and overriding the key used when authenticating against the API
* Generate a single key for all organization repositories when authenticating a new user
* Return a non-zero exit code from `hex.outdated` when dependencies are outdated
* Generate two API keys when authenticating, one encrypted with write access, and one unencrypted with only read access
* Add ownership levels to `hex.owner` task
* When resolving, try all possible backtrack branches and select the best solution
* Improve formatting of multi-line validation errors
* Do not use `:maintainers` package configuration field
* Change `hex.organization` to generate keys owned by organization instead of the user generating them
* Add options to `hex.organization key` for revoking and listing keys owned by organization
* Improve interface for `hex.user key` and `hex.organization key`, the following commands have changed:
  * `hex.user key --generate` => `hex.user key generate`
  * `hex.user key --list` => `hex.user key list`
  * `hex.user key --revoke KEY_NAME` => `hex.user key revoke KEY_NAME`
  * `hex.user key --revoke-all` => `hex.user key revoke --all`
  * `hex.organization key ORGANIZATION` => `hex.organization key ORGANIZATION generate`

## v0.17.8 (2018-07-01)

### Bug fixes

* Fix private packages on Windows

## v0.17.7 (2018-04-20)

### Bug fixes

* Fix crash when unpacking tarballs with broken symlinks
* Correct the type of build tools package metadata

## v0.17.6 (2018-04-18)

### Bug fixes

* Fix crash when printing resolver output when having lock entries from other SCMs

## v0.17.5 (2018-04-18)

### Bug fixes

* Fix crash when printing resolver output for old lock files

## v0.17.4 (2018-04-18)

### Enhancements

* Tarball and registry code has been extracted to the `hex_erl` package
* Hide retired versions when showing latest release in `hex.info` task
* Add `hex.docs offline` and `hex.docs` online tasks
* Add `--key-name` flag to key generation tasks
* Add `:exclude_patterns` to package config for excluding files from package
* Resolver now backtracks children before parents to improve versions selected when backtracking
* Change some errors to warnings when building private packages
* Group resolved dependency output into unchanged, updated, and downgraded when running `deps.get` and `deps.update` tasks
* Add authentication to `hex.docs` task for showing private package documentation
* Improve error message when package fetch times out
* General improvements to tasks when accessing organizations

### Bug fixes

* Fix wrong publish message when using `--organization` flag in `hex.publish` task
* Set file times inside tarballs to 2000-01-01 to fix tars on FAT file systems
* Fix `hex.docs open` task on Windows

## v0.17.3 (2018-01-17)

### Bug fixes

* Handle missing package descriptions in `hex.search` task
* Fix printing of package checksum after publishing

## v0.17.2 (2018-01-16)

### Enhancements

* Increase `hex.publish` timeouts and make it configurable with `:http_timeout` config and `HEX_HTTP_TIMEOUT` variable
* Test key before adding it with `hex.organization auth NAME --key KEY`
* Remove pre-release publish restriction for private packages
* Add package descriptions to `hex.search` task
* Improve error message when there are no versions matching requirement
* Add latest stable version to `hex.search` task
* Add `metadata.config` file to checked out dependency directory
* Warn if we detect a lock entry from a newer Hex version
* Add `hex.build --output` and `hex.build --unpack` tasks
* Preserve symlinks and empty directories in tar
* Simplify Hex output on deps.get
* General improvements to tarball creation and unpacking
* List umbrella children's top level dependencies in `hex.outdated`
* Include `.formatter.exs` file in default package builds
* Prompt user when authentication is required
* Automatically auth all organizations when authing user with `hex.user auth`
* Highlight if a package release has been retired in `hex.info`
* Display package website links in `mix hex.owner packages`

### Bug fixes

* Do not crash if failing to write tarball
* Disable HTTP pipelining to avoid bugs in HTTP client
* Also purge registry etags when repository source changed
* Retry HTTP requests on `:socket_closed_remotely` errors
* Fix package tarballs being reproducible
* Authenticate HTTP requests for `hex.search`
* Populate managers when initially getting dependencies
* Check dependencies on `hex.audit` and `hex.publish`
* Fix fetching of private packages that overrides public packages
* Fix HTTP redirect handling
* Don't display internal configs in `hex.config`

## v0.17.1 (2017-08-29)

### Enhancements

* Improve error message when package does not exist
* Improve error message when no versions exist for given requirement
* Add `--key` flag to `hex.organization auth` to authorize by giving a key directly without supplying a password
* Add `hex.organization key` to generate a key for accessing the organization's repository

## v0.17.0 (2017-08-28)

### Private packages and organizations

Hex.pm is adding support for private packages with organizations. See https://hex.pm/docs/private for more details. To authorize an organization on your machine run `mix hex.organization auth acme`, this will store the organization's repository details in Hex so that you can fetch packages from the repository. As soon as you are added as a member to an organization you can administer and publish packages, if you have the appropriate role, with the `--organization` flag or by setting the `:organization` option on the package configuration.

Different from the last release packages will always be pulled from the default `hexpm` repository and you have to override it with the `:organization` or `:repo` options on the dependency configuration.

### Enhancements

* Add `hex.organization` task
* Rename `hex.user key` flag `--remove*` to `--revoke*` to clarify what it does
* Add `--organization` flag to tasks working on packages
* Add `:organization` option to package configuration
* Add support for publishing to organizations
* Improve error message when docs task is missing
* Add `--confirm` flag to `hex.publish` task

### Bug fixes

* Fix version validation exceptions
* Reintroduce `HEX_MIRROR` environment variable
* Preserve file modes when building tarball
* Disallow `:app` option for dependencies

## v0.16.1 (2017-06-22)

### Enhancements

* Add `mix hex.repo show` task for showing repo configuration
* Improve error message if there are no releases for given requirement in the registry
* Add `mix hex.audit` task for checking for retired packages

### Bug fixes

* Do not try to publish docs if package publish failed
* Do not update lock entry if only metadata changed
* Do not show authentication details when printing URLs
* Fix password reset
* Fix race condition where some entries may not be cached if they were added just before application closed
* Support PAX tarballs, created on OTP 20, when using older OTP versions. Additionally, make it less likely PAX tarballs are created

## v0.16.0 (2017-04-18)

### Multiple repository support

This version adds support for using packages from multiple repositories. With the `hex.repo` task additional repositories can be added to Hex. With it you can add additional repositories or replace the default "hexpm" repository by running `mix hex.repo add hexpm ...`, check the docs for more information. To use a dependency from another repository add `repo: :my_other_repo` to the dependency definition in `mix.exs` and make sure you have added `my_other_repo` with `mix hex.repo add my_other_repo`. Dependencies of a package will be automatically pulled from the same repository as the parent package unless otherwise stated with the `:repo` option on the dependency definition.

### Enhancements

* Add `hex.repo` task
* Move `hex.key` tasks to `hex.user keys`
* Warn or error if publishing a package with pre-release dependencies

### Bug fixes

* Do not check for updates when running in offline mode
* Fix an issue where dependency resolution could take a very long time
* Do not publish docs if publishing the package failed
* Fix an issue where HTTP timeouts could cause the application to freeze
* Ensure managers always exist in the lock

## v0.15.0 (2016-12-24)

### Package retirement

With this new release you can mark versions of your packages as retired when you no longer recommend its use. This can be because the release has a serious security flaw, something went wrong with the release so that it's unusable or because the package has been renamed or deprecated. A retired version is still usable and fetchable but it will show as retired on hex.pm and when resolved Hex will show a warning to the user with the retirement message.

### Enhancements

* Add --module flag to `hex.docs` task
* Changed `hex.outdated` task to show if a dependency can be updated
* Add `hex.retire` task for package retirement
* Warn when resolving retired packages
* Restrict number of default SSL ciphers

### Bug fixes

* Do not make conditional HTTP request if file is missing
* Ensure cache file is saved when Hex exits

## v0.14.1 (2016-11-24)

### Enhancements

* Add environment variable `HEX_HTTP_CONCURRENCY` for limiting number of concurrent HTTP requests

### Bug fixes

* Fix compatibilities with older Elixir version (<= 1.1)
* Ensure build tools are unique in mix.lock and when publishing
* Fix `hex.docs open` opening websites on Unix systems
* Do not crash on diverged dependencies with conflicting SCMs
* Fix some duplicate HTTP requests on slow networks
* Limit concurrent registry HTTP requests

## v0.14.0 (2016-10-28)

### New registry format

Hex has switched to a new registry format that is more efficient and will scale better as the registry grows. The new registry format is encoded with protocol buffers and is split into multiple files (one file per package) to avoid fetching one big file with data you will not need. The resolver will make more HTTP requests but will in total fetch much less data. The specification for the new format can be found here: https://github.com/hexpm/specifications/pull/10. The old ETS based registry format is no longer supported in the client but will continue to be available from the registry for the foreseeable future.

### Enhancements

* `hex.docs open` will by default open the online hexdocs for the given package
* An `--offline` option has been added to `hex.docs open` for opening docs stored on your local filesystem and it will automatically fetch the docs if they are not available locally
* Only support secure SSL ciphers and safe SSL versions (support for SSLv3 has been dropped)
* Improvements to the language in the resolver error messages

### Bug fixes

* Fix an issue where duplicate build tool names could be added to the package metadata

## v0.13.2 (2016-09-19)

### Bug fixes

* Only error on non-Hex dependencies when building

## v0.13.1 (2016-09-19)

### Enhancements

* Most warnings on `hex.publish` are now errors

### Bug fixes

* Fix bug where the old config format was not readable
* Convert old config format to new format on every read
* Fix `HEX_UNSAFE_REGISTRY` negation

## v0.13.0 (2016-07-30)

### Enhancements

* Inform about new Hex version in `hex.info`
* Support `extra` metadata field
* Print package checksum when building and publishing
* Warn if using registry from cache
* Show creation time of API keys in `hex.keys list`
* Improve the error message if OTP has broken SNI in `:ssl` application
* Verify dependencies from registry against lock
* Hex will now automatically encrypt your local API key, use `hex.user passphrase` to change the encryption passphrase
* Improve resolver error message to mention behavior of pre-releases and overrides
* Improve error message if a dependency has configured the OTP application name incorrectly for another dependency
* `hex.publish` now also publishes docs by default, use `hex.publish package` and `hex.publish docs` to respectively publish package and docs independently
* `hex.docs` will now open or fetch documentation tarballs
* `hex.key remove` will now also de-auth the user if the local API key was removed
* Add status messages when publishing and reverting

### Bug fixes

* Fix bug where the client was fetching packages even when lock is OK
* Fix resolver sometimes not producing any backtrack output
* Verify certificate against correct hostname after redirect

## v0.12.1 (2016-05-31)

### Enhancements

* Only show proxy settings when MIX_DEBUG=1
* Add retries to idempotent requests

### Bug fixes

* Fix crash when you get multiple backtrack messages

## v0.12.0 (2016-05-15)

### Enhancements

* Add package checksums to lock, ensuring a locked package can not change its content
* Add managers and deps to lock, allowing Hex to run without loading the registry
* Align deps fetching output from scm
* Update hex.pm repo URL to https://repo.hex.pm
* Link to policies when registering account
* Update CoC links
* Improve conflict messages
* Improve error messages when ex_doc is missing when publishing docs
* Show app name of dependency in `hex.info`
* Warn about long package descriptions

### Bug fixes

* Fix `HEX_UNSAFE_HTTPS` environment variable and `unsafe_https` config

## v0.11.5 (2016-04-07)

### Enhancements

* Add more registry metrics to `hex.info`

### Bug fixes

* Fix a bug where Hex was about a bit too enthusiastic when informing the user of new versions
* Fix some missing future-proofing of lock

## v0.11.4 (2016-04-06)

### Enhancements

* Use HTTPS to Hex.pm repository
* Make lock backwards compatible by treating it as a list and only matching on the front

### Bug fixes

* Correctly show update notification
* Remove duplicate parents from backtrack messages
* Fix invalid message in `hex.outdated` if locked version is a pre-release

## v0.11.3 (2016-03-14)

### Bug fixes

* Do not crash if registry fails to fetch
* Remove force update of registry if it is more than a week old

## v0.11.2 (2016-03-11)

### Enhancements

* Verify registry signature against public key
* Improve missing registry error message
* Deprecate `HEX_CDN` in favor of `HEX_REPO` and `HEX_MIRROR`. See the `hex` task for more information
* Deprecate `:cdn_url` config in favor of `:repo_url` and `mirror_url`. See the `hex.config` task for more information
* Improve performance of parallel package fetching
* Use fastly instead of S3 for the Hex.pm repository
* Add `--delete` option to `hex.config` task

### Bug fixes

* Show local time in hex.info
* Correctly unlock all dependencies on `deps.update`
* Always fetch registry if it's missing or known to be old

## v0.11.1 (2016-03-03)

### Bug fixes

* Fix incorrect build version check
* Fix parsing of requirements without spaces

## v0.11.0 (2016-03-03)

### Enhancements

* Append the OTP version to the user_agent function
* Improve output of http request timeout errors
* Warn if `:manager` or `:compile` is set on dependencies when publishing
* Add `--pre` flag to `hex.outdated`
* Use erlang binary term encoding for API instead of elixir encoding
* Pull package name from correct source when publish docs
* Pass canonical url to ex_doc task
* Change hexdocs links to use https
* Add `hex.outdated APP` to list all requirements on given dependency
* Do not allow pre-releases for dependencies unless the requirement uses a pre-release version
* Optimize version cache memory usage

### Bug fixes

* Fix incorrect build version check for dev versions of Elixir
* Fix loop when backtracking in resolver
* Fix timeout errors on slow systems

## v0.10.4 (2016-01-26)

### Enhancements

* Make the experimental resolver the default

### Bug fixes

* Ensure registry can be opened/closed multiple times
* Ensure `hex.search` task handles empty results
* Fix experimental resolvers only backtracking on parents that had requirements that failed
* Fix merging of overlapping parent and package versions in backtrack messages

## v0.10.3 (2016-01-23)

### Bug fixes

* Fix bug when umbrella child has dependency with `:only`

## v0.10.2 (2016-01-22)

### Enhancements

* General optimizations in dependency resolver
* Add experimental faster backtracker that does more aggressive backtracking, set environment variable `HEX_EXPERIMENTAL_RESOLVER=1` to use it
* Merge backtrack messages that have similar parents
* Merge multiple versions into version ranges when possible for more succinct backtrack messages

### Bug fixes

* Reduce memory usage when resolver produces many backtrack messages

## v0.10.1 (2016-01-15)

### Bug fixes

* Fix a crash when a dependency is missing its version requirement

## v0.10.0 (2016-01-14)

### Enhancements

* Add support for authentication when using HTTP proxies
* Add more build information to `hex.info` task to ease debugging
* Greatly improve backtracking error messages
* Prevent packages for being published without a description
* Improve error printing when S3 return errors
* Improve output from `hex.outdated` task
* Warn if a package dependency is missing its requirement
* Improve error message from `hex.docs` task when `ex_doc` dependency is missing
* Remove useless output when fetching dependencies
* Improve package output in `hex.info` task

### Bug fixes

* Fix a rare bug that could cause the resolver to go into an infinite loop
* UTF8 encode package metadata
* Only list missing files if `:files` is set
* Fix bug when umbrella child has dependency with `:only`

## v0.9.0 (2015-09-25)

### Enhancements

* Pass build tool information to Mix (supported in Elixir 1.1.0)
* Make Hex a proper OTP application
* Update CA store
* Warn if files are missing when building package
* Improve error message when resolution fails because of a locked dependency
* Add `hex.registry` task for loading and dumping registry
* Add `HEX_OFFLINE` for running in offline mode which skips fetching registry and packages
* Add `hex.build` task for building package without publishing
* Reduce noise when users gets lots of resolution errors and generally improve their output
* Add Server Name Indication support for HTTPS requests
* Add `HEX_UNSAFE_HTTPS` for disabling certificate checking
* Rename `:contributors` metadata to `:maintainers` to better reflect purpose of field

### Bug fixes

* `HEX_API` no longer automatically adds `api/` to URL
* Fix crash when user doesn't explicitly override Hex package when needed
* Fix bug where metadata in package tarball was not properly UTF8 encoded
* Fix error message when registry file is missing
* Support `hex.outdated` task for umbrella projects
* Do not raise on bad data in a users old lock

## v0.8.3 (2015-07-17)

### Security fixes

* Fix a bug that would trust any certificate in the certificate chain signed by a trusted CA, this could allow the certificate, that is not a CA, to issue and sign new certificates for any host

## v0.8.2 (2015-07-13)

### Enhancements

* Sort dependency resolver results

### Bug fixes

* Fix build_tools metadata being sent incorrectly

## v0.8.1 (2015-07-12)

### Enhancements

* Warn if registry file is missing when loading deps

### Bug fixes

* Consider new optional requirements for already activated dependency
* Add multiple build tools to metadata

## v0.8.0 (2015-05-19)

### Enhancements

* Warn if using insecure SSL because of old OTP version
* Use yellow test for warning text
* Include build_tools in release metadata
* Print more metadata when publishing

### Bug fixes

* Fix an error when printing an http status codes
* Always fetch new registry if it's older than 7 days

## v0.7.5 (2015-04-12)

### Enhancements

* Add task `hex.user test` for testing user authentication.
* Add task `hex.outdated` for listing outdated packages compared to the registry.
* Update CA store as of April 3.
* Inform user if authentication failed because they did not confirm email.
* Improve error message for unsupported tarball version.

### Bug fixes

* Fix a bug where overriding a Hex dependency with a non-Hex dependency was ignored when the overriding at least two levels deep in the dependency tree

## v0.7.4 (2015-03-16)

### Bug fixes

* Include all conflicting requirements in backtrack message
* Fix a bug where backtrack message failed on optional requests

## v0.7.3 (2015-03-04)

### Bug fixes

* Fix an error when merging locked and optional dependencies

## v0.7.2 (2015-03-04)

### Enhancements

* Print messages on backtracks if dependency resolution failed, this is intended to help users resolve conflicts

### Bug fixes

* Fix a bug where a dependency converged in mix did not consider all its requirements
* Fix a bug where dependencies in the lock was considered even if they weren't requested

## v0.7.1 (2015-02-15)

### Bug fixes

* Fix updating the registry

## v0.7.0 (2015-02-15)

### Enhancements

* Print proxy options on startup
* Add `mix hex.user password reset` and remove `mix hex.user update`
* Create version 3 tarballs with erlang term encoded metadata

### Bug fixes

* Verify peer certificate against CA certificate public key in `partial_chain`
* Fix a bug where overriding a Hex dependency with a non-Hex dependency was ignored when the overriding happened in a sub-dependency
* Create hex directory before writing registry

## v0.6.2 (2015-01-02)

### Enhancements

* Add PKIX hostname verification according to RFC6125
* Improve error messages from HTTP error codes
* Improve HTTP performance
* Add config options `api_url`, `cdn_url`, `http_proxy` and `https_proxy`
* Support both doc/ and docs/ as documentation directory

## v0.6.1 (2014-12-11)

### Enhancements

* Convert config file to erlang term file

## v0.6.0 (2014-10-12)

### Enhancements

* Add support for packages with a different OTP application name than the package name
* Add task `mix hex.docs` for uploading project documentation
* Add email confirmation

### Bug fixes

* Allow you to change your password with `mix hex.user update`
* Correctly display dependencies in `mix hex.info PACKAGE VERSION`
* Verify peer certificates when fetching tarball

## v0.5.0 (2014-09-19)

### Enhancements

* Verify peer certificate for SSL (only available in OTP 17.3)
* Reduce archive size with compiler option `debug_info: false`
* Add support for config as an erlang term file
* Warn if Hex was built against a different major.minor Elixir version

## v0.4.3 (2014-09-06)

## v0.4.2 (2014-08-31)

### Enhancements

* Add task `hex.user whoami` that prints the locally authorized user
* Add task `hex.user deauth` to deauthorize the local user
* Rename environment variable `HEX_URL` to `HEX_API` to not confuse it with `HEX_CDN`

### Bug fixes

* Print newline after progress bar

## v0.4.1 (2014-08-12)

### Enhancements

* Add progress bar for uploading the tarball when publishing
* Compare tarball checksum against checksum in registry
* Bump tarball support to version 3
* Rename task for authenticating on the local machine from `hex.key new` to `hex.user auth`
* Remove the ability to pass password as a CLI parameter

### Bug fixes

* Support lower-case proxy environment variables
* Remove any timeouts when fetching package tarballs
