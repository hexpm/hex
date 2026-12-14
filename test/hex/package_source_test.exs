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

  test "an unavailable docs dependency warns without leaking exception details" do
    assert Source.add(@meta, docs: fn -> raise "private details" end) == @meta
    output = shell_output()
    assert output =~ "Couldn't evaluate :docs"
    refute output =~ "private details"
  end

  test "without Git the project URL takes precedence, with explicit refs preserved" do
    path = System.fetch_env!("PATH")

    try do
      System.put_env("PATH", tmp_path("no-git"))
      docs = [source_url: "https://bitbucket.org/acme/lib", source_ref: "release/1"]

      assert Source.add(@meta, docs: docs).source_url_pattern ==
               "https://bitbucket.org/acme/lib/src/release/1/%{path}"

      assert Source.add(@meta, source_url: "https://gitlab.com/group/sub/lib.git/", docs: docs).source_url_pattern ==
               "https://gitlab.com/group/sub/lib/-/blob/release/1/%{path}"

      assert Source.add(@meta, []).source_url_pattern == @repo <> "/blob/HEAD/%{path}"
      assert Source.add(@meta, source_url: docs[:source_url]) == @meta
    after
      System.put_env("PATH", path)
    end
  end

  test "recognizes GitLab subgroups and Bitbucket checkouts" do
    in_tmp(fn ->
      File.mkdir!("docs")
      File.write!("docs/index.md", "")
      File.write!("README.md", "<a href=\"docs\">Docs</a>")
      sha = source_checkout()

      for {repo, route} <- [
            {"https://gitlab.com/group/sub/demo", "-/blob"},
            {"https://bitbucket.org/acme/demo", "src"}
          ] do
        git(["remote", "set-url", "origin", repo <> ".git"])
        meta = Source.add(@meta, source_url: repo)
        assert meta.source_url_pattern == "#{repo}/#{route}/#{sha}/%{path}"
        assert meta.source_paths == [["README.md", "docs", "docs", "directory"]]
      end
    end)
  end

  test "only an unambiguous repository link supplies the project root" do
    links = %{"Sponsor" => "https://github.com/sponsors/person", "Issues" => @repo <> "/issues"}
    meta = %{@meta | links: links}
    assert Source.add(meta, []) == meta
    meta = %{@meta | links: Map.merge(links, %{"Source" => @repo, "GitHub" => @repo <> ".git"})}
    assert Source.add(meta, []).source_url_pattern == @repo <> "/blob/HEAD/%{path}"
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
      assert meta.source_url_pattern == @repo <> "/blob/#{sha}/%{path}"

      assert meta.source_paths == [
               ["CHANGELOG.md", "examples", "examples", "directory"],
               ["README.md", "examples", "examples", "directory"]
             ]

      git(["tag", "v1"])
      tagged = Source.add(@meta, docs: [source_ref: "v1"])
      assert tagged.source_url_pattern == @repo <> "/blob/v1/%{path}"
      assert tagged.source_paths == [["README.md", "examples", "examples", "directory"]]
      assert Source.add(@meta, docs: [source_url_pattern: tagged.source_url_pattern]) == tagged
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
      assert Source.add(@meta, []).source_url_pattern == @repo <> "/blob/#{sha}/%{path}"
      File.write!("generated.ex", "ignored")

      assert Source.add(%{@meta | files: ["generated.ex"]}, []).source_url_pattern ==
               @repo <> "/blob/HEAD/%{path}"

      File.write!("README.md", "dirty")
      git(["add", "README.md"])
      assert Source.add(@meta, []).source_url_pattern == @repo <> "/blob/HEAD/%{path}"
      File.write!("README.md", "clean")
      git(["remote", "set-url", "origin", "git@github.com:someone/fork.git"])
      assert Source.add(@meta, []).source_url_pattern == @repo <> "/blob/HEAD/%{path}"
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
        assert source.source_url_pattern == @repo <> "/blob/#{sha}/grpc/%{path}"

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
      sha = source_checkout()
      git(["tag", "v1"])

      File.cd!("grpc", fn ->
        config = [source_url: @repo <> "/tree/master/grpc", docs: [source_ref: "v1"]]
        source = Source.add(@meta, config)
        assert source.source_url_pattern == @repo <> "/blob/#{sha}/grpc/%{path}"

        assert source.source_paths == [
                 ["README.md", "grpc/lib/resolver.ex", "grpc/lib/resolver.ex", "file"]
               ]

        assert Source.add(@meta, docs: [source_url_pattern: @repo <> "/blob/v1/grpc/%{path}"]) ==
                 source

        assert Source.add(@meta, source_url: @repo <> "/tree/master/other") == @meta

        assert Source.add(@meta, source_url: @repo, docs: [source_ref: "future"]).source_url_pattern ==
                 @repo <> "/blob/future/grpc/%{path}"

        File.write!("README.md", "changed")
        dirty = Source.add(@meta, config)
        assert dirty.source_url_pattern == @repo <> "/blob/v1/grpc/%{path}"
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
