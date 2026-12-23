defmodule NostrBackend.ArticleCache do
  require Logger
  alias NostrBackend.Content
  alias NostrBackend.NostrClient

  # Type definitions
  @type pubkey :: binary()
  @type relay_urls :: [binary()]
  @type article :: Content.article()
  @type article_list :: [article()]
  @type article_id :: binary()
  @type article_query ::
          %{
            kind: integer(),
            identifier: binary(),
            author: binary(),
            relays: relay_urls()
          }
          | %{
              kind: integer(),
              identifier: binary(),
              author: binary()
            }
          | %{
              kind: integer(),
              identifier: binary()
            }
          | %{
              id: article_id(),
              relays: relay_urls()
            }
          | %{
              id: article_id()
            }
          | binary()
  @type cache_result :: {:ok, article()} | {:error, binary()}
  @type cache_result_list :: {:ok, article_list()} | {:error, binary()}

  @cache_name :articles_cache
  # 24 hours
  @ttl_in_seconds 86_400

  @spec get_article(article_query()) :: cache_result()
  def get_article(article_id) do
    case get_cached_article(article_id) do
      {:ok, article} ->
        {:ok, article}

      :miss ->
        with {:ok, article} <- load_article(article_id) do
          Cachex.put(@cache_name, article_id, article, ttl: @ttl_in_seconds)
          {:ok, article}
        end
    end
  end

  @doc """
  Returns a cached article without fetching from relays.
  """
  @spec get_cached_article(article_query()) :: {:ok, article()} | :miss
  def get_cached_article(article_id) do
    case Cachex.get(@cache_name, article_id) do
      {:ok, article} when not is_nil(article) ->
        Logger.debug("Article found in cache")
        {:ok, article}

      _ ->
        :miss
    end
  end

  @doc """
  Fetches all articles from a specific author.
  Returns {:ok, articles} or {:error, reason}
  """
  @spec get_author_articles(pubkey(), relay_urls()) :: cache_result_list()
  def get_author_articles(pubkey, relays \\ []) do
    case NostrClient.fetch_author_articles(pubkey, relays) do
      {:ok, events} ->
        articles =
          events
          |> Enum.map(fn event ->
            event
            |> Content.parse_article_event()
            |> maybe_put_raw_event(event)
          end)
          |> Enum.filter(&(&1 != %{}))
          |> Enum.sort_by(fn article -> article.published_at end, :desc)

        # Cache each article
        Enum.each(articles, fn article ->
          Cachex.put(@cache_name, article.article_id, article, ttl: @ttl_in_seconds)
        end)

        {:ok, articles}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Fetches articles from multiple authors in a single request.
  Returns {:ok, articles} or {:error, reason}
  """
  @spec get_multiple_authors_articles([pubkey()], relay_urls(), keyword()) :: cache_result_list()
  def get_multiple_authors_articles(pubkeys, relays \\ [], opts \\ []) do
    case NostrClient.fetch_multiple_authors_articles(pubkeys, relays, opts) do
      {:ok, events} ->
        articles =
          events
          |> Enum.map(fn event ->
            event
            |> Content.parse_article_event()
            |> maybe_put_raw_event(event)
          end)
          |> Enum.filter(&(&1 != %{}))
          |> Enum.sort_by(fn article -> article.published_at end, :desc)

        # Cache each article
        Enum.each(articles, fn article ->
          Cachex.put(@cache_name, article.article_id, article, ttl: @ttl_in_seconds)
        end)

        {:ok, articles}

      {:error, reason} ->
        {:error, reason}
    end
  end

  @spec load_article(article_query()) :: cache_result()
  defp load_article(%{kind: kind, identifier: identifier, author: author, relays: relays}) do
    fetch_with_fallback(relays, fn target_relays ->
      NostrClient.fetch_article_by_address(kind, author, identifier, target_relays)
    end)
  end

  @spec load_article(article_query()) :: cache_result()
  defp load_article(%{kind: kind, identifier: identifier, author: author}) do
    kind
    |> NostrClient.fetch_article_by_address(author, identifier)
    |> article_from_fetch()
  end

  @spec load_article(article_query()) :: cache_result()
  defp load_article(%{kind: kind, identifier: identifier}) do
    kind
    |> NostrClient.fetch_article_by_address(identifier)
    |> article_from_fetch()
  end

  @spec load_article(article_query()) :: cache_result()
  defp load_article(%{id: id, relays: relays}) do
    fetch_with_fallback(relays, fn target_relays ->
      NostrClient.fetch_article_by_id(id, target_relays)
    end)
  end

  @spec load_article(article_query()) :: cache_result()
  defp load_article(article_id) do
    case NostrClient.fetch_article(article_id) do
      {:ok, events} ->
        case newest_event(events) do
          nil -> {:error, "No events found for article"}
          event -> {:ok, build_article_from_event(event)}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  # NIP-19 relay lists are hints. A miss or error there is not proof the
  # article is absent, so try the default relays that were not already queried.
  defp fetch_with_fallback(relays, fetch_fun) do
    case fetch_fun.(relays) do
      {:ok, _relay, [_ | _]} = found ->
        article_from_fetch(found)

      missed ->
        case untried_default_relays(relays) do
          [] ->
            article_from_fetch(missed)

          remaining ->
            Logger.info(
              "Article missing on hinted relays #{inspect(relays)}, trying #{inspect(remaining)}"
            )

            remaining
            |> fetch_fun.()
            |> article_from_fetch()
        end
    end
  end

  defp article_from_fetch({:ok, relay, events}) do
    case newest_event(events) do
      nil ->
        {:error, "No events found for article"}

      event ->
        article =
          event
          |> Content.parse_article_event()
          |> Map.put(:relays, [relay])
          |> maybe_put_raw_event(event)

        {:ok, article}
    end
  end

  defp article_from_fetch({:error, reason}), do: {:error, reason}

  defp untried_default_relays(tried) do
    tried_keys = MapSet.new(List.wrap(tried), &normalize_relay/1)

    NostrClient.default_relay_urls()
    |> Enum.reject(fn relay -> MapSet.member?(tried_keys, normalize_relay(relay)) end)
  end

  defp normalize_relay(url) when is_binary(url) do
    url
    |> String.trim()
    |> String.trim_trailing("/")
    |> String.downcase()
  end

  defp normalize_relay(_), do: ""

  defp newest_event(events) do
    events
    |> List.wrap()
    |> Enum.reduce(nil, fn event, best ->
      cond do
        best == nil -> event
        event_created_at(event) > event_created_at(best) -> event
        true -> best
      end
    end)
  end

  defp event_created_at({_, _, event}), do: event_created_at(event)
  defp event_created_at(%{"created_at" => timestamp}) when is_integer(timestamp), do: timestamp
  defp event_created_at(_), do: 0

  defp build_article_from_event(event) do
    event
    |> Content.parse_article_event()
    |> maybe_put_raw_event(event)
  end

  defp maybe_put_raw_event(article, event) do
    case normalize_event(event) do
      nil -> article
      normalized -> Map.put(article, :raw_event, normalized)
    end
  end

  defp normalize_event({_, _, %{} = event_map}), do: event_map
  defp normalize_event(%{} = event_map), do: event_map
  defp normalize_event(_), do: nil
end
