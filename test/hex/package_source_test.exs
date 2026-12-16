defmodule Hex.Package.SourceTest do
  use HexTest.Case
  alias Hex.Package.Source

  @repo "https://github.com/acme/demo"
  @meta %{files: ["README.md"], links: %{"GitHub" => @repo}}

  test "explicit patterns take precedence and keep the configured subdirectory" do
    pattern = "https://github.com/rusterlium/rustler/blob/rustler-0.38.0/rustler_mix/%{path}"
    docs = fn -> [source_url_pattern: pattern <> "#L%{line}"] end
    meta = Source.add(@meta, source_url: @repo, docs: docs)
    assert meta.source_url_pattern == pattern
    refute Map.has_key?(meta, :source_paths)

    custom = "https://code.example.org/view/%{path}"
    assert Source.add(@meta, docs: [source_url_pattern: custom]).source_url_pattern == custom
  end

  test "unusable patterns don't break package builds or fall through to a different source" do
    for pattern <- [
          nil,
          fn _, _ -> "dynamic" end,
          "http://example.org/%{path}",
          "https://user:password@example.org/%{path}",
          "https://example.org/%{path}/%{line}",
          "https://example.org/%{path}/%{path}",
          "https://example.org/../%{path}",
          "https://example.org/%{path}?token=abc",
          @repo <> "/blob/%{path}/file",
          @repo <> "/blob/main/" <> String.duplicate("a", 2048) <> "/%{path}"
        ] do
      assert Source.add(@meta, docs: [source_url_pattern: pattern]) == @meta
    end
  end

  test "keeps the configured repository when an ExDoc pattern cannot be serialized" do
    for pattern <- [fn _, _ -> "dynamic" end, "https://example.org/%{path}?plain=1"] do
      source =
        Source.add(@meta,
          source_url: @repo,
          docs: [source_ref: "v1", source_url_pattern: pattern]
        )

      assert source.source_url == @repo
      assert source.source_ref == "v1"
      refute Map.has_key?(source, :source_url_pattern)
    end

    assert Source.add(@meta, source_url: @repo, docs: [source_url_pattern: nil]) == @meta

    assert Source.add(@meta, source_url: nil, docs: [source_url: "https://example.org/demo"]).source_url ==
             "https://example.org/demo"
  end

  test "an unavailable docs dependency warns without leaking exception details" do
    assert Source.add(@meta, source_url: @repo, docs: fn -> raise "private details" end).source_url ==
             @repo

    output = shell_output()
    assert output =~ "Couldn't evaluate :docs, ignoring its source options"
    refute output =~ "private details"
  end

  test "without Git the project URL takes precedence, with explicit refs preserved" do
    path = System.fetch_env!("PATH")

    try do
      System.put_env("PATH", tmp_path("no-git"))
      docs = [source_url: "https://bitbucket.org/acme/lib", source_ref: "release/1"]

      assert %{source_url: "https://bitbucket.org/acme/lib", source_ref: "release/1"} =
               Source.add(@meta, docs: docs)

      root = Source.add(@meta, source_url: "https://gitlab.com/group/sub/lib.git/", docs: docs)
      assert root.source_url == "https://gitlab.com/group/sub/lib"
      assert root.source_ref == "release/1"
      refute Map.has_key?(root, :source_url_pattern)
      assert Source.add(@meta, []) == Map.put(@meta, :source_url, @repo)
      assert Source.add(@meta, source_url: docs[:source_url]).source_url == docs[:source_url]
    after
      System.put_env("PATH", path)
    end
  end

  test "only the project source URL overrides docs options" do
    docs = fn ->
      [
        source_url: "https://github.com/acme/other",
        source_ref: "release/1#tag",
        source_directory: "apps/demo"
      ]
    end

    meta =
      Source.add(@meta,
        source_url: @repo,
        source_ref: "ignored",
        source_directory: "other",
        source_url_pattern: "https://other.example/%{path}",
        docs: docs
      )

    assert meta.source_url == @repo
    assert meta.source_ref == "release/1#tag"
    assert meta.source_directory == "apps/demo"
    refute Map.has_key?(meta, :source_url_pattern)
    custom = "https://example.org/view/%{path}"

    meta =
      Source.add(@meta,
        source_url: "https://example.org/lib",
        docs: [source_url_pattern: custom, source_directory: "my lib", source_ref: "v2"]
      )

    assert meta.source_url == "https://example.org/lib"
    assert meta.source_ref == "v2"
    assert meta.source_directory == "my lib"
    assert meta.source_url_pattern == custom
  end

  test "skips invalid repository settings" do
    for url <- [
          "https://user:pass@github.com/acme/demo",
          "https://example.org/repo?secret",
          "https://example.org/../repo"
        ] do
      assert Source.add(@meta, source_url: url) == @meta
      assert Source.add(@meta, docs: [source_url: url]) == @meta
    end

    for {field, value} <- [
          source_ref: "../main",
          source_directory: "/absolute",
          source_directory: "a\\b"
        ] do
      assert Source.add(@meta, docs: [{field, value}]) == @meta
    end
  end

  test "recognizes GitLab subgroups and Bitbucket checkouts" do
    in_tmp(fn ->
      File.mkdir!("docs")
      File.write!("docs/index.md", "")
      File.write!("README.md", "<a href=\"docs\">Docs</a>")
      sha = source_checkout()

      for repo <- [
            "https://gitlab.com/group/sub/demo",
            "https://bitbucket.org/acme/demo"
          ] do
        git(["remote", "set-url", "origin", repo <> ".git"])
        meta = Source.add(@meta, source_url: repo)
        assert meta.source_url == repo
        assert meta.source_ref == sha
        assert meta.source_paths == [["README.md", "docs", "docs", "directory"]]
      end
    end)
  end

  test "explicit patterns preserve the full configured branch when checking directories" do
    in_tmp(fn ->
      File.mkdir_p!("apps/demo/examples")
      File.write!("apps/demo/examples/example.ex", "")
      File.write!("apps/demo/README.md", "[examples](examples)")
      source_checkout()
      git(["branch", "release/1"])

      File.cd!("apps/demo", fn ->
        pattern = @repo <> "/blob/release/1/apps/demo/%{path}"

        meta =
          Source.add(@meta,
            source_url: @repo,
            docs: [
              source_ref: "release/1",
              source_directory: "apps/demo",
              source_url_pattern: pattern
            ]
          )

        assert meta.source_ref == "release/1"
        assert meta.source_paths == [["README.md", "examples", "apps/demo/examples", "directory"]]

        for suffix <- ["/", ".git"] do
          assert Source.add(@meta,
                   source_url: @repo <> suffix,
                   docs: [source_ref: "release/1", source_url_pattern: pattern]
                 ) == meta
        end
      end)
    end)
  end

  test "only an unambiguous repository link supplies the project root" do
    links = %{"Sponsor" => "https://github.com/sponsors/person", "Issues" => @repo <> "/issues"}
    meta = %{@meta | links: links}
    assert Source.add(meta, []) == meta
    meta = %{@meta | links: Map.merge(links, %{"Source" => @repo, "GitHub" => @repo <> ".git"})}
    assert Source.add(meta, []).source_url == @repo
    meta = %{@meta | links: Map.put(meta.links, "Repository", "https://github.com/acme/other")}
    assert Source.add(meta, []) == meta
  end

  test "only directories referenced from the selected documents get entries" do
    in_tmp(fn ->
      File.mkdir!("examples")
      File.write!("examples/demo.ex", "")
      File.write!("LICENSE", "")
      File.write!("README.markdown", "[other](examples)")

      File.write!("README.md", """
      [examples](./examples/?foo=1#bar) [license](LICENSE) [unknown](missing)
      [duplicate](examples) [outside](../../examples) [external](//elsewhere/examples)
      """)

      File.write!("CHANGELOG.md", "[ref]: /examples")
      sha = source_checkout()
      meta = Source.add(%{@meta | files: ~w(README.md README.markdown CHANGELOG.md)}, [])
      assert meta.source_ref == sha

      assert meta.source_paths == [
               ["CHANGELOG.md", "examples", "examples", "directory"],
               ["README.md", "examples", "examples", "directory"]
             ]

      git(["tag", "v1"])
      tagged = Source.add(@meta, docs: [source_ref: "v1"])
      assert tagged.source_ref == "v1"
      assert tagged.source_paths == [["README.md", "examples", "examples", "directory"]]

      assert Source.add(@meta, docs: [source_url_pattern: @repo <> "/blob/v1/%{path}"]).source_paths ==
               tagged.source_paths

      refute Map.has_key?(Source.add(@meta, docs: [source_ref: "v2"]), :source_paths)
    end)
  end

  test "checks packaged bytes against the commit, independently of the index and unrelated files" do
    in_tmp(fn ->
      File.write!("README.md", "clean")
      File.write!(".gitignore", "generated.ex")
      sha = source_checkout()
      git(["remote", "set-url", "origin", "https://user:password@github.com/acme/demo.git"])
      File.write!("unrelated", "new")
      assert Source.add(@meta, []).source_ref == sha
      File.write!("generated.ex", "ignored")

      refute Map.has_key?(Source.add(%{@meta | files: ["generated.ex"]}, []), :source_ref)

      File.write!("README.md", "dirty")
      git(["add", "README.md"])
      refute Map.has_key?(Source.add(@meta, []), :source_ref)
      File.write!("README.md", "clean")
      git(["remote", "set-url", "origin", "git@github.com:someone/fork.git"])
      refute Map.has_key?(Source.add(@meta, []), :source_ref)
    end)
  end

  test "resolves copied READMEs from the repository root and parent links from the project" do
    in_tmp(fn ->
      File.mkdir_p!("grpc/lib")
      File.write!("grpc/lib/resolver.ex", "source")
      File.write!("grpc/CHANGELOG.md", "[license](../LICENSE-MIT) [bad](../../LICENSE-MIT)")
      File.write!("LICENSE-MIT", "")
      File.write!("README.md", "[resolver](grpc/lib/resolver.ex#L1) ![](logo%20image.png)")
      File.write!("logo image.png", "")
      sha = source_checkout()
      File.cp!("README.md", "grpc/README.md")

      File.cd!("grpc", fn ->
        meta = %{@meta | files: ~w(README.md CHANGELOG.md lib lib/resolver.ex)}
        source = Source.add(meta, [])
        assert source.source_ref == sha
        assert source.source_directory == "grpc"

        assert source.source_paths == [
                 ["README.md", "grpc/lib/resolver.ex", "grpc/lib/resolver.ex", "file"],
                 ["README.md", "logo image.png", "logo image.png", "file"]
               ]

        File.write!("README.md", "different")
        refute Map.has_key?(Source.add(meta, []), :source_paths)
      end)
    end)
  end

  test "verifies a tree URL, named ref and the directory in a project README" do
    in_tmp(fn ->
      File.mkdir_p!("grpc/lib")
      File.write!("grpc/lib/resolver.ex", "source")
      File.write!("grpc/README.md", "[resolver](grpc/lib/resolver.ex) [license](../LICENSE)")
      File.write!("LICENSE", "")
      source_checkout()
      git(["tag", "v1"])

      File.cd!("grpc", fn ->
        config = [source_url: @repo <> "/tree/master/grpc", docs: [source_ref: "v1"]]
        source = Source.add(@meta, config)
        assert source.source_url == @repo
        assert source.source_ref == "v1"
        assert source.source_directory == "grpc"

        assert source.source_paths == [
                 ["README.md", "grpc/lib/resolver.ex", "grpc/lib/resolver.ex", "file"]
               ]

        pattern = @repo <> "/blob/v1/grpc/%{path}"

        assert Source.add(@meta, docs: [source_url_pattern: pattern]) ==
                 Map.put(source, :source_url_pattern, pattern)

        assert Source.add(@meta, source_url: @repo <> "/tree/master/other") == @meta

        assert %{source_ref: "future", source_directory: "grpc"} =
                 Source.add(@meta, source_url: @repo, docs: [source_ref: "future"])

        refute Map.has_key?(
                 Source.add(@meta, docs: [source_directory: "different"]),
                 :source_paths
               )

        File.write!("README.md", "changed")
        dirty = Source.add(@meta, config)
        assert dirty.source_ref == "v1"
        assert dirty.source_directory == "grpc"
        refute Map.has_key?(dirty, :source_paths)
      end)
    end)
  end

  test "omits paths above the server's entry or byte limit" do
    in_tmp(fn ->
      for {count, width} <- [{257, 3}, {80, 120}] do
        names = for i <- 1..count, do: String.pad_leading(to_string(i), width, "x")
        File.write!("README.md", Enum.map(names, &"[link](#{&1})\n"))
        tree = Map.new(names, &{&1, {"040000", "hash"}})

        assert Hex.Package.SourcePaths.entries(["README.md"], %{
                 tree: tree,
                 prefix: "",
                 bases: %{}
               }) == []
      end
    end)
  end
end
