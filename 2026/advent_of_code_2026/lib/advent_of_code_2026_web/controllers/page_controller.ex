defmodule AdventOfCode2026Web.PageController do
  use AdventOfCode2026Web, :controller

  def home(conn, _params) do
    render(conn, :home)
  end
end
