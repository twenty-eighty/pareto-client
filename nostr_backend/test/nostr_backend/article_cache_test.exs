defmodule NostrBackend.ArticleCacheTest do
  use ExUnit.Case, async: false

  alias NostrBackend.ArticleCache

  @author "866e013908559f15c5eff9d1295453082f01a1fb5f40a25bcf0776a36a9334e5"
  @identifier "article-cache-fallback"
  @hint "wss://missing.example"

  setup do
    originals = %{
      by_address: Application.get_env(:nostr_backend, :fetch_article_by_address),
      by_id: Application.get_env(:nostr_backend, :fetch_article_by_id)
    }

    on_exit(fn ->
      restore(:fetch_article_by_address, originals.by_address)
      restore(:fetch_article_by_id, originals.by_id)
    end)

    :ok
  end

  test "a hinted address misses, then the article is loaded from the other default relays" do
    query = address_query([@hint])

    Application.put_env(:nostr_backend, :fetch_article_by_address, fn _kind,
                                                                      _author,
                                                                      _id,
                                                                      relays ->
      send(self(), {:relays, relays})

      if @hint in relays do
        {:ok, @hint, []}
      else
        {:ok, "wss://nostr.pareto.town", [event(20, "from the other relays")]}
      end
    end)

    on_exit(fn -> Cachex.del(:articles_cache, query) end)

    assert {:ok, article} = ArticleCache.get_article(query)
    assert article.title == "from the other relays"

    assert_receive {:relays, [@hint]}
    assert_receive {:relays, rest}
    refute @hint in rest
    assert "wss://nostr.pareto.town" in rest
    assert "wss://nostr.pareto.space" in rest
  end

  test "a relay already covered by the hint is not queried again" do
    hinted = "wss://nostr.pareto.town/"
    query = address_query([hinted])

    on_exit(fn -> Cachex.del(:articles_cache, query) end)

    Application.put_env(:nostr_backend, :fetch_article_by_address, fn _kind,
                                                                      _author,
                                                                      _id,
                                                                      relays ->
      send(self(), {:relays, relays})

      if Enum.any?(relays, &(normalize(&1) == normalize(hinted))) and length(relays) == 1 do
        {:error, "hint down"}
      else
        {:ok, "wss://nos.lol", [event(20, "elsewhere")]}
      end
    end)

    assert {:ok, article} = ArticleCache.get_article(query)
    assert article.title == "elsewhere"

    assert_receive {:relays, [^hinted]}
    assert_receive {:relays, rest}
    refute Enum.any?(rest, &(normalize(&1) == normalize(hinted)))
  end

  test "an article found on the hinted relay is kept, including the newest copy" do
    query = address_query([@hint])

    Application.put_env(:nostr_backend, :fetch_article_by_address, fn _kind,
                                                                      _author,
                                                                      _id,
                                                                      relays ->
      send(self(), {:relays, relays})
      {:ok, @hint, [event(10, "older"), event(30, "newer")]}
    end)

    on_exit(fn -> Cachex.del(:articles_cache, query) end)

    assert {:ok, article} = ArticleCache.get_article(query)
    assert article.title == "newer"
    assert_receive {:relays, [@hint]}
    refute_receive {:relays, _}
  end

  test "a hinted event id misses, then the article is loaded from the other default relays" do
    query = %{id: "abc123event", relays: [@hint]}

    Application.put_env(:nostr_backend, :fetch_article_by_id, fn _id, relays ->
      send(self(), {:relays, relays})

      if relays == [@hint] do
        {:ok, @hint, []}
      else
        {:ok, "wss://nos.lol", [event(20, "id fallback")]}
      end
    end)

    on_exit(fn -> Cachex.del(:articles_cache, query) end)

    assert {:ok, article} = ArticleCache.get_article(query)
    assert article.title == "id fallback"
    assert_receive {:relays, [@hint]}
    assert_receive {:relays, rest}
    refute @hint in rest
  end

  defp address_query(relays) do
    %{kind: 30023, author: @author, identifier: @identifier, relays: relays}
  end

  defp event(created_at, title) do
    %{
      "id" => "event-#{created_at}",
      "kind" => 30023,
      "pubkey" => @author,
      "created_at" => created_at,
      "content" => "hello",
      "tags" => [["d", @identifier], ["title", title]]
    }
  end

  defp normalize(url) do
    url |> String.trim() |> String.trim_trailing("/") |> String.downcase()
  end

  defp restore(key, nil), do: Application.delete_env(:nostr_backend, key)
  defp restore(key, value), do: Application.put_env(:nostr_backend, key, value)
end
