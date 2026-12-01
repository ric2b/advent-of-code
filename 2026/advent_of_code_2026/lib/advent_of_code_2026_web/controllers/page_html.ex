defmodule AdventOfCode2026Web.PageHTML do
  @moduledoc """
  This module contains pages rendered by PageController.

  See the `page_html` directory for all templates available.
  """
  use AdventOfCode2026Web, :html

  embed_templates "page_html/*"
end
