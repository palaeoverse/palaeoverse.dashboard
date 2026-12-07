####### The Palaeoverse Zulip workspace

### Update

.zulip_get <- function(path, ...) {
  httr2::request("https://palaeoverse.zulipchat.com/api/v1") |>
    httr2::req_url_path_append(path) |>
    httr2::req_url_query(...) |>
    httr2::req_auth_basic(
      Sys.getenv("ZULIP_EMAIL"),
      Sys.getenv("ZULIP_API_KEY")
    ) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
}

# Zulip reports when each member joined, so one call rebuilds the whole series
# and this snapshot replaces the stored one. Only the dates are kept: "data/" is
# public, and names and emails have no place in it.
.zulip_members <- function() {
  members <- .zulip_get("users")$members

  # Bots are not people. Members who left stay listed, deactivated or deleted
  # alike, with `is_active` false.
  members <- Filter(function(x) !isTRUE(x$is_bot), members)
  data.frame(
    # "2023-03-01T10:23:45.123456+00:00": only the day is of use
    date_joined = as.Date(substr(
      vapply(members, function(x) x$date_joined, character(1)),
      1,
      10
    )),
    is_active = vapply(members, function(x) isTRUE(x$is_active), logical(1))
  )
}

# Messages posted in each web-public channel (readable without an account), over
# the past `days` and in total: the dashboard is public, so it only shows what
# anyone could already see. Channels with no recent post are kept, with 0.
.zulip_posts <- function(days = 30) {
  channels <- Filter(
    function(x) isTRUE(x$is_web_public) && !isTRUE(x$is_archived),
    .zulip_get("streams")$streams
  )
  cutoff <- as.numeric(Sys.time()) - days * 86400

  # Messages come newest first, a page at a time, back to the very first one so
  # that the total can be counted too. The "channels: web-public" narrow reads
  # every web-public channel, not only those the API account is subscribed to.
  channel_ids <- integer()
  times <- numeric()
  anchor <- "newest"
  repeat {
    page <- .zulip_get(
      "messages",
      anchor = anchor,
      include_anchor = if (anchor == "newest") "true" else "false",
      num_before = 1000,
      num_after = 0,
      narrow = '[{"operator": "channels", "operand": "web-public"}]',
      apply_markdown = "false"
    )
    messages <- page$messages
    times <- c(times, vapply(messages, function(x) x$timestamp, numeric(1)))
    channel_ids <- c(
      channel_ids,
      vapply(messages, function(x) x$stream_id, integer(1))
    )
    if (isTRUE(page$found_oldest) || !length(messages)) {
      break
    }
    anchor <- format(
      min(vapply(messages, function(x) x$id, numeric(1))),
      scientific = FALSE
    )
  }

  ids <- vapply(channels, function(x) x$stream_id, integer(1))
  data.frame(
    channel = vapply(channels, function(x) x$name, character(1)),
    posts = vapply(
      ids,
      function(id) sum(channel_ids == id & times >= cutoff),
      integer(1)
    ),
    posts_total = vapply(ids, function(id) sum(channel_ids == id), integer(1))
  )
}

update_zulip <- function() {
  if (
    !nzchar(Sys.getenv("ZULIP_EMAIL")) || !nzchar(Sys.getenv("ZULIP_API_KEY"))
  ) {
    message("ZULIP_EMAIL or ZULIP_API_KEY is not set: skipping the Zulip stats")
    return(invisible(NULL))
  }
  .write(.try(.zulip_members(), "zulip members"), "zulip.rds")
  .write(.try(.zulip_posts(), "zulip posts"), "zulip_posts.rds")
}

### Read

# Cumulative number of current members by the day they joined. Those who have
# since left are left out of the whole series: Zulip doesn't report when they
# left, so they can't be counted only up to that day.
zulip_members <- function() {
  members <- .read("zulip.rds")
  .cumulative_by_day(members$date_joined[members$is_active])
}

# Posts per web-public channel over the 30 days before the last refresh, busiest
# first.
zulip_posts <- function() {
  posts <- .read("zulip_posts.rds")
  if (is.null(posts)) {
    return(NULL)
  }
  posts[order(-posts$posts, posts$channel), , drop = FALSE]
}
