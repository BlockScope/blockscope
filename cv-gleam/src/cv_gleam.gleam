//// Progressive enhancement of the CV at blockscope.com/cv: this script links
//// the timeline blocks, their key letters and the work entries, shows the
//// exact months of a block on hover, and filters the entries by technology
//// or by kind of engagement.
////
//// Everything the script needs is in the markup: `data-id` ties a block, its
//// key letter and its entry together, and `data-label`, `data-from` and
//// `data-to` carry what the tooltip shows. State lives in CSS classes:
//// `is-lit` and `is-dim` while hovering and while a filter is on, so the
//// filter's matches light the way a hovered client does, `is-on` on the
//// active filter control and `is-hidden` on entries the filter drops.
//// Anything with a `data-tags` is an entry to the filter, which takes in the
//// Earlier line for C++.
//// Entries of one client share a `data-client` and light together, and the
//// repeat-client arrows of the PDF are drawn in the right margin from the
//// same geometry as the PDF's, following the filter. In print the PDF's
//// language braces are drawn too, unless a filter is on.

import gleam/float
import gleam/int
import gleam/javascript/array
import gleam/list
import gleam/result
import gleam/string
import plinth/browser/document
import plinth/browser/dom_rect
import plinth/browser/dom_token_list
import plinth/browser/element.{type Element, AfterEnd}
import plinth/browser/event
import plinth/browser/window

pub fn main() -> Nil {
  case document.query_selector("#content-cv") {
    Error(Nil) -> Nil
    Ok(root) -> enhance(root)
  }
}

fn enhance(root: Element) -> Nil {
  add_class(root, "is-interactive")
  let tip = make_tip()
  let status = make_status()
  list.each(all("[data-id]"), link(_, tip))
  list.each(all(".stack > code"), split_tags)
  list.each(all(".tag"), fn(tag) {
    let name = element.text_content(tag)
    case list.any(all("[data-tags]"), keeps(ByTag(name), _)) {
      True -> {
        element.add_event_listener(tag, "click", fn(_) {
          toggle_filter(tag, ByTag(name), status)
        })
        Nil
      }
      // A technology no entry is tagged with, so not a filter.
      False -> add_class(tag, "is-none")
    }
  })
  list.each(leader_keys(), fn(key) {
    let text = element.text_content(key)
    let mark = string.slice(text, 0, 1)
    let label = text |> string.split(" (") |> list.first |> result.unwrap(text)
    add_class(key, "tl-key")
    element.add_event_listener(key, "click", fn(_) {
      toggle_filter(key, ByMark(mark, label), status)
    })
  })
  document.add_event_listener("keydown", fn(ev) {
    case event.key(ev) {
      "Escape" -> clear_filter(status)
      _ -> Nil
    }
  })
  add_class(root, "has-pen")
  redraw()
  on_fonts(redraw)
  on_resize(redraw)
  on_print(redraw)
}

// The pen -------------------------------------------------------------------

/// Draw the repeat-client arrows and footnote into the page's pen overlay,
/// and the language braces too when asked, skipping any whose entries a
/// filter has hidden.
@external(javascript, "./pen_ffi.mjs", "draw_pen")
fn draw_pen(root: Element, braces: Bool) -> Nil

@external(javascript, "./pen_ffi.mjs", "on_fonts")
fn on_fonts(f: fn() -> Nil) -> Nil

@external(javascript, "./pen_ffi.mjs", "on_resize")
fn on_resize(f: fn() -> Nil) -> Nil

/// Called as the page is laid out for printing and again after.
@external(javascript, "./pen_ffi.mjs", "on_print")
fn on_print(f: fn() -> Nil) -> Nil

/// Whether the page is laid out for print at this moment.
@external(javascript, "./pen_ffi.mjs", "is_printing")
fn is_printing() -> Bool

/// Draw the pen again after any change to what is showing or how wide it
/// is: arrows only on screen, the braces too on paper unless a filter is on.
fn redraw() -> Nil {
  case document.query_selector("#content-cv") {
    Ok(root) -> draw_pen(root, is_printing() && !filtering())
    Error(Nil) -> Nil
  }
}

fn filtering() -> Bool {
  all(".is-on") != []
}

// Linked highlighting and jumping -------------------------------------------

fn link(el: Element, tip: Element) -> Nil {
  let id = data(el, "id")
  let is_block = element.matches(el, ".tl")
  let is_entry = element.matches(el, "li")
  element.add_event_listener(el, "mouseenter", fn(_) {
    light(id)
    case is_block {
      True -> show_tip(tip, el)
      False -> Nil
    }
  })
  element.add_event_listener(el, "mouseleave", fn(_) {
    unlight()
    hide_tip(tip)
  })
  case is_entry {
    True -> Nil
    False -> {
      element.add_event_listener(el, "click", fn(_) { jump_to(id) })
      Nil
    }
  }
}

/// Light everything sharing the id, and the other engagements of the same
/// client, and dim the rest. An arrow stays lit when it touches a lit entry.
fn light(id: String) -> Nil {
  light_ids(kin(id))
}

/// Light these ids wherever they appear, entries, key letters and blocks, and
/// dim everything else.
fn light_ids(ids: List(String)) -> Nil {
  list.each(all("[data-id]"), fn(other) {
    let lit = list.contains(ids, data(other, "id"))
    set_class(other, "is-lit", lit)
    set_class(other, "is-dim", !lit)
  })
  list.each(all("svg.pen g[data-from]"), fn(arrow) {
    let touches =
      list.contains(ids, data(arrow, "from"))
      || list.contains(ids, data(arrow, "to"))
    set_class(arrow, "is-dim", !touches)
  })
}

/// The ids of every entry of the same client as this one, itself included.
fn kin(id: String) -> List(String) {
  let client = case
    document.query_selector("#content-cv li[data-id=\"" <> id <> "\"]")
  {
    Ok(entry) -> data(entry, "client")
    Error(Nil) -> ""
  }
  case client {
    "" -> [id]
    _ -> all("li[data-client=\"" <> client <> "\"]") |> list.map(data(_, "id"))
  }
}

/// Back to the resting state: nothing lit, unless a filter is on, in which
/// case its matches are lit again.
fn unlight() -> Nil {
  list.each(all("[data-id]"), fn(other) {
    remove_class(other, "is-lit")
    remove_class(other, "is-dim")
  })
  list.each(all("svg.pen g[data-from]"), remove_class(_, "is-dim"))
  case all(".is-on") {
    [] -> Nil
    _ -> light_ids(filtered_ids())
  }
}

/// The ids of the entries a filter has kept.
fn filtered_ids() -> List(String) {
  all("[data-tags]:not(.is-hidden)")
  |> list.map(data(_, "id"))
  |> list.filter(fn(id) { id != "" })
}

fn jump_to(id: String) -> Nil {
  case document.query_selector("#content-cv li[data-id=\"" <> id <> "\"]") {
    Ok(entry) -> element.scroll_into_view(entry)
    Error(Nil) -> Nil
  }
}

// Tooltip with the exact months ---------------------------------------------

fn make_tip() -> Element {
  let tip = document.create_element("div")
  element.set_attribute(tip, "class", "tl-tip")
  element.set_attribute(tip, "style", "display:none")
  element.append_child(document.body(), tip)
  tip
}

fn show_tip(tip: Element, block: Element) -> Nil {
  let from = data(block, "from")
  let to = data(block, "to")
  let when = case from == to {
    True -> from
    False -> from <> "–" <> to
  }
  element.set_text_content(tip, data(block, "label") <> " " <> when)
  let rect = element.get_bounding_client_rect(block)
  let win = window.self()
  let left = dom_rect.x(rect) +. int.to_float(window.scroll_x(win))
  let top =
    dom_rect.y(rect)
    +. dom_rect.height(rect)
    +. int.to_float(window.scroll_y(win))
    +. 4.0
  element.set_attribute(tip, "style", "left:" <> px(left) <> ";top:" <> px(top))
}

fn hide_tip(tip: Element) -> Nil {
  element.set_attribute(tip, "style", "display:none")
}

fn px(x: Float) -> String {
  float.to_string(x) <> "px"
}

// Filtering by technology tag or by kind of engagement ----------------------

type Filter {
  ByTag(String)
  ByMark(mark: String, label: String)
}

/// Split a tag like `[Haskell, Z3]` into one clickable span per technology.
fn split_tags(code: Element) -> Nil {
  let spans =
    element.text_content(code)
    |> string.drop_start(1)
    |> string.drop_end(1)
    |> string.split(", ")
    |> list.map(fn(name) { "<span class=\"tag\">" <> name <> "</span>" })
    |> string.join(", ")
  element.set_inner_html(code, "[" <> spans <> "]")
}

/// The leader keys of the timeline rows: `$=full-time (`, `#=part-time (` and
/// `†=self-funded (`. The trips key starts with `=` and is not a filter.
fn leader_keys() -> List(Element) {
  all("pre.timeline span.date")
  |> list.filter(fn(el) {
    let text = element.text_content(el)
    string.contains(text, "=") && !string.starts_with(text, "=")
  })
}

fn toggle_filter(control: Element, filter: Filter, status: Element) -> Nil {
  let was_on = element.matches(control, ".is-on")
  clear_filter(status)
  case was_on {
    True -> Nil
    False -> {
      add_class(control, "is-on")
      element.set_attribute(control, "title", "click again to clear")
      apply_filter(filter, status)
    }
  }
}

fn clear_filter(status: Element) -> Nil {
  list.each(all(".is-on"), fn(control) {
    remove_class(control, "is-on")
    element.remove_attribute(control, "title")
  })
  list.each(all("a.tl-cmd"), element.set_attribute(_, "style", "display:none"))
  list.each(all("[data-tags]"), remove_class(_, "is-hidden"))
  list.each(all("div.work-history:has(ul)"), remove_class(_, "is-hidden"))
  unlight()
  element.set_text_content(status, "")
  element.set_attribute(status, "style", "display:none")
  redraw()
}

fn apply_filter(filter: Filter, status: Element) -> Nil {
  let entries = all("[data-tags]")
  list.each(entries, fn(entry) {
    set_class(entry, "is-hidden", !keeps(filter, entry))
  })
  // A section with nothing left to show goes too, heading and all. Only the
  // sections with a list: the Earlier line shares its wrapper with the chart
  // and hides on its own.
  list.each(all("div.work-history:has(ul)"), fn(section) {
    let empty =
      element.query_selector_all(section, "[data-tags]:not(.is-hidden)")
      |> array.to_list
      |> list.is_empty
    set_class(section, "is-hidden", empty)
  })
  // The matches light as a hovered client does, in the list and the chart.
  unlight()
  let label = case filter {
    ByTag(name) -> name
    ByMark(_, label) -> label
  }
  element.set_inner_html(
    status,
    "showing " <> label <> " <span class=\"tl-clear\">[× clear]</span>",
  )
  element.remove_attribute(status, "style")
  list.each(all("a.tl-cmd"), fn(cmd) {
    element.set_inner_html(
      cmd,
      "<code>$> clear --filter=\"" <> label <> "\"</code>",
    )
    element.remove_attribute(cmd, "style")
  })
  redraw()
}

fn keeps(filter: Filter, entry: Element) -> Bool {
  case filter {
    ByTag(name) -> list.contains(entry_tags(entry), name)
    ByMark(mark, _) ->
      case first(entry, "span > code:nth-of-type(2)") {
        Ok(code) -> element.text_content(code) == mark
        Error(Nil) -> False
      }
  }
}

/// An entry's technologies, listed in its `data-tags`. Nothing is shown on
/// the entry itself, as in the PDF; the header groups are the controls.
fn entry_tags(entry: Element) -> List(String) {
  case data(entry, "tags") {
    "" -> []
    tags -> string.split(tags, ", ")
  }
}

/// A status line under the timeline, in the style of the chart, that names
/// the active filter and clears it when clicked, and a `$> clear` command
/// among the buttons under the skill groups that does the same. Both are
/// hidden until a filter is on.
fn make_status() -> Element {
  let status = document.create_element("pre")
  element.set_attribute(status, "class", "tl-status")
  element.set_attribute(status, "style", "display:none")
  element.set_attribute(status, "title", "click to clear (Esc)")
  element.add_event_listener(status, "click", fn(_) { clear_filter(status) })
  case document.query_selector("#content-cv p.skills") {
    Ok(skills) -> {
      let cmd = document.create_element("a")
      element.set_attribute(cmd, "class", "tl-cmd")
      element.set_attribute(cmd, "role", "button")
      element.set_attribute(cmd, "href", "#")
      element.set_attribute(cmd, "style", "display:none")
      element.set_attribute(cmd, "title", "show all entries (Esc)")
      element.add_event_listener(cmd, "click", fn(ev) {
        event.prevent_default(ev)
        clear_filter(status)
      })
      let _ = element.insert_adjacent_element(skills, AfterEnd, cmd)
      Nil
    }
    Error(Nil) -> Nil
  }
  case document.query_selector("#content-cv pre.timeline") {
    Ok(timeline) ->
      case element.parent_element(timeline) {
        Ok(parent) -> element.append_child(parent, status)
        Error(Nil) -> Nil
      }
    Error(Nil) -> Nil
  }
  status
}

// DOM helpers ---------------------------------------------------------------

fn all(selector: String) -> List(Element) {
  array.to_list(document.query_selector_all("#content-cv " <> selector))
}

/// The first descendant matching the selector. Not `element.query_selector`:
/// plinth 0.11's binding of it returns a JavaScript `Error` object rather than
/// a Gleam `Error` when nothing matches, so a `case` on it falls through.
fn first(el: Element, selector: String) -> Result(Element, Nil) {
  element.query_selector_all(el, selector) |> array.to_list |> list.first
}

fn data(el: Element, key: String) -> String {
  element.dataset_get(el, key) |> result.unwrap("")
}

fn add_class(el: Element, name: String) -> Nil {
  dom_token_list.add(element.class_list(el), array.from_list([name]))
}

fn remove_class(el: Element, name: String) -> Nil {
  dom_token_list.remove(element.class_list(el), array.from_list([name]))
}

fn set_class(el: Element, name: String, on: Bool) -> Nil {
  case on {
    True -> add_class(el, name)
    False -> remove_class(el, name)
  }
}
