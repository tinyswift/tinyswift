# Making a release

Nothing is ever published by a push or a merge. A release takes two
deliberate steps by someone who can write to this repository.

1. **Prepare**, in a pull request:
   * the version in `Cargo.toml`, `Cargo.lock` and `selfhost/driver/main.swift`
     (`toolVersion`);
   * its notes in `docs/release-notes/<version>.md`;
   * for the first release: a `LICENSE` file, `license` in `Cargo.toml`, and
     the notes that say there is no release yet removed from
     `docs/getting-started.md` and `README.md`.
2. **Draft:** on GitHub, Actions → *Release downloads* → *Run workflow*, with
   *draft* ticked. It builds the downloads, installs them and follows the
   getting started guide on every platform, and then puts them into a draft
   release. The public doesn't see a draft, and there is no tag yet.
3. **Publish:** look at the draft under Releases and press *Publish release*.
   That makes the tag `v<version>`, and from then on `install.sh` finds the
   release.
4. **Check:** run the `curl` line of the guide on a clean machine.

A bad release can be deleted, but people may have it already; fix it with a
new version instead of changing its files.

## On your own machine

```sh
pip install -r scripts/dist-requirements.txt
scripts/dist.sh linux-x86_64 linux-aarch64 linux-riscv64    # on a Mac: macos-aarch64 macos-x86_64
scripts/check-install.sh target/downloads
```

The downloads are in `target/downloads`. The Linux ones are static
executables linked against musl, with mimalloc, because musl's own allocator
makes the compiler take twice as long.
