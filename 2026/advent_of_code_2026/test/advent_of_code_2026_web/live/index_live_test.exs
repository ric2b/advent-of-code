defmodule AdventOfCode2026Web.IndexLiveTest do
  use AdventOfCode2026Web.ConnCase, async: true

  import Phoenix.LiveViewTest

  alias AdventOfCode2026.Day

  test "links unlocked days and disables locked ones", %{conn: conn} do
    {:ok, view, _html} = live(conn, ~p"/")

    for {day, status} <- Day.all() do
      assert has_element?(view, "a[href='/day/#{day}']") == (status != :locked)
    end

    assert has_element?(view, "a[href='/day/1']", "★★")
  end
end
