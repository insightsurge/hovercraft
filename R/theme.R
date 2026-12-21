# Themes. A theme is a few roles (colours, a corner, a shadow, a typeface) for light and for dark, and the base and
# blocks the helpers in theme-elements.R style, written as CSS variables in a <style> block. The engine reads its own
# variables, falling back to the page's bslib variables, so a role left out keeps whatever the page gives. The shapes: a
# constructor with `light`, `dark`, `mode`, `base` and the blocks, one function that turns every accepted form into the
# one object, `+` that adds two themes, and `format()`/`print()` that show a recreating call.

# role -> the engine's variable, after `--<prefix>-`.
tip_roles <- c(
  bg = "tip-bg",
  text = "tip-ink",
  border = "tip-line",
  code_bg = "tip-code-bg",
  pulse = "tip-pulse",
  radius = "tip-radius",
  shadow = "tip-shadow",
  font = "tip-font"
)
# `pulse` is the colour of the glow around an item (inst/pulse/pulse.css reads it); no helper sets it, and no contrast
# is measured for it.
tip_colour_roles <- c("bg", "text", "border", "code_bg", "pulse")

# What the engine draws by default on a bslib page, for a role the theme leaves out when a pair is measured: a shade of
# the page, Bootstrap's tertiary background with the page's own text colour, in the page's mode (a little darker than a
# light page, a little lighter than a dark one). The values are those of bslib's default Bootstrap 5 theme, read from
# the CSS that `bslib::bs_theme(version = 5)` compiles (bslib 0.12.0): `--bs-tertiary-bg` and `--bs-body-color`, in
# light and under `[data-bs-theme="dark"]`. A page without bslib gets the engine's own fallbacks, a little different but
# as readable.
tip_assumed <- list(
  light = c(bg = "#f8f8f8", text = "#1d1f21"),
  dark = c(bg = "#292d34", text = "#dee2e6")
)

# The page colour of each mode that a translucent fill is measured over: bslib's default `--bs-body-bg`.
tip_page <- list(light = "#ffffff", dark = "#1d1f21")

# What a preset draws where the theme leaves something out, read from the preset's own file: for light and dark, in the
# shape of `tip_assumed`, its `bg`, its `ink` (the role `text`), its `line` (the role `border`), its `code_bg`, `muted`,
# `link`, `accent` and `focus`; its `blocks`, with their words, fill, edge and band in the shape of a theme's; and
# `chip`, whether it draws the corner buttons
# on a chip of the tip's own fill. A theme beats a preset value by value, so a theme given with a preset is measured
# against these. A `chip` the style's toolbar sets (tip_toolbar(chip = )) replaces the preset's. NULL for no preset or
# "none", unless the toolbar sets a chip: then the tip bslib draws by default, with that chip.
tip_preset_assumed <- function(preset, chip = NULL) {
  if (is.null(preset) || identical(preset, tip_preset_none())) {
    return(if (!is.null(chip)) c(tip_assumed, list(chip = chip)))
  }
  file <- tip_preset_file(preset)
  roles <- function(mode) {
    got <- file[[mode]]
    unlist(list(
      bg = got$bg,
      text = got$ink,
      border = got$line,
      code_bg = got$code_bg,
      muted = got$muted,
      link = got$link,
      accent = got$accent,
      focus = got$focus
    ))
  }
  blocks <- lapply(file$blocks, function(block) {
    pair <- function(key) unlist(list(light = block$light[[key]], dark = block$dark[[key]]))
    list(colour = pair("ink"), fill = pair("bg"), border = pair("line"), bleed = block$bleed)
  })
  list(light = roles("light"), dark = roles("dark"), blocks = blocks, chip = chip %||% isTRUE(file$buttons_chip))
}

tip_theme_abort <- function(message, ..., call, .envir = parent.frame()) {
  tip_abort(message, class = "hc_error_theme", ..., call = call, .envir = .envir)
}

# `pulse =` of tip_theme(): the colour of the pulse, one colour for both modes or a light and dark pair, as the helpers
# take a colour. It is the `pulse` role of `light` and `dark`, given another way, and not both ways at once. Returns
# `light` and `dark` with the role in them.
tip_pulse_colour <- function(pulse, light, dark, call) {
  if (is.null(pulse)) {
    return(list(light = light, dark = dark))
  }
  got <- tip_read_colour(pulse)
  if (is.null(got)) {
    tip_theme_abort(
      c(
        "{.arg pulse} is not valid: {.val {paste(format(pulse), collapse = ' ')}}.",
        i = paste0("It takes ", tip_kinds()$colour$takes, ".")
      ),
      call = call
    )
  }
  if (!is.null(light$pulse) || !is.null(dark$pulse)) {
    tip_theme_abort(
      c(
        "{.arg pulse} and the {.val pulse} role of {.arg light} or {.arg dark} set the same thing.",
        i = "Give the pulse colour one way."
      ),
      call = call
    )
  }
  # One colour is that colour in both modes, so a theme added to this one cannot leave a dark value of its own behind.
  mode <- function(name) if (name %in% names(got)) got[[name]]
  light$pulse <- mode("light")
  dark$pulse <- mode("dark") %||% mode("light")
  list(light = light, dark = dark)
}

# A role given as an argument (`tip_theme(bg = )`): the roles go inside `light` and `dark`, so say that.
tip_check_role_arguments <- function(..., args, call) {
  roles <- setdiff(intersect(...names(), names(tip_roles)), "pulse")
  if (length(roles)) {
    role <- roles[[1]]
    tip_theme_abort(
      c(
        "{.arg ...} must be empty.",
        x = paste0("{.arg ", role, "} is a role, not an argument of {.fn tip_theme}."),
        i = paste0("Give it as {.code light = list(", role, " = )} and {.code dark = list(", role, " = )}."),
        i = "The arguments are {.arg {args}}."
      ),
      call = call
    )
  }
  invisible()
}

# One role's value as CSS, or an error that says what the role takes.
tip_role_value <- function(value, role, where, call) {
  if (role %in% tip_colour_roles) {
    got <- tip_colour(value)
    fix <- "a colour name, hex, {.code rgb()} or {.code rgba()} text, three numbers from 0 to 255, or a CSS variable"
  } else if (role == "radius") {
    got <- tip_length(value)
    # The helpers read a radius the same way (tip_kinds()$radius), and say the same.
    fix <- tip_kinds()$radius$takes
  } else if (tip_is_var(value)) {
    got <- tip_var(value)
    fix <- ""
  } else {
    got <- tip_css_text(value)
    fix <- if (role == "shadow") "CSS {.code box-shadow} text" else "CSS {.code font-family} text"
    fix <- paste0(fix, " (letters, digits, spaces and , . ' \" ( ) # % _ + * - only), or a CSS variable")
  }
  if (is.null(got)) {
    tip_theme_abort(
      c(
        "The {.field {role}} role in {.arg {where}} is not valid: {.val {paste(format(value), collapse = ' ')}}.",
        i = paste0("It takes ", fix, ".")
      ),
      call = call
    )
  }
  got
}

# A named list of roles as a named list of CSS values, in the order given.
tip_roles_clean <- function(x, where, call) {
  if (is.null(x)) {
    return(list())
  }
  renamed <- c(ink = "text", line = "border")
  old <- intersect(names(x), names(renamed))
  if (length(old)) {
    tip_theme_abort(
      c(
        "{.arg {where}} has {.val {old}}, which {?is no longer a role/are no longer roles}.",
        i = paste0("Use ", paste0("{.val ", renamed[old], "}", collapse = " and "), " instead.")
      ),
      call = call
    )
  }
  unknown <- setdiff(names(x), names(tip_roles))
  if (length(unknown)) {
    tip_theme_abort(
      c(
        "{.arg {where}} has {.val {unknown}}, which {?is/are} not a role.",
        i = paste0(
          "The roles are ",
          paste0("{.val ", names(tip_roles), "}", collapse = ", "),
          ".",
          tip_near(unknown[[1]], names(tip_roles))
        )
      ),
      call = call
    )
  }
  out <- lapply(names(x), function(role) tip_role_value(x[[role]], role, where, call))
  stats::setNames(out, names(x))
}

# `base` and `blocks` hold the helpers' objects (theme-elements.R); `mode_given` says whether the call gave `mode`, so
# that the right side of `+` changes the mode only when it was asked to. `from_page` holds, for light and dark, the
# roles read from a bslib theme that the engine draws on that page with no theme at all (the edge, Bootstrap's border
# colour), so the contrast check leaves them to the page while they keep that value.
new_tip_theme <- function(
  light = list(),
  dark = list(),
  mode = "auto",
  tokens = list(),
  base = NULL,
  blocks = list(),
  mode_given = FALSE,
  from_page = list()
) {
  structure(
    list(
      light = light,
      dark = dark,
      mode = mode,
      tokens = tokens,
      base = base,
      blocks = blocks,
      mode_given = mode_given,
      from_page = from_page
    ),
    class = "hc_tip_theme"
  )
}

#' A theme for the tips
#'
#' `r lifecycle::badge("experimental")`
#' Sets how the tips look: the fill, words, border and code background, the corner, the shadow and the typeface, for
#' light and for dark, and, with [tip_base()], [tip_font()] and [tip_box()], each part of a tip. A role left out keeps
#' what the page gives: the tip reads Bootstrap's variables where the page has them (bslib), so a page that already has
#' a `bslib::bs_theme()` needs no theme, and its tips follow light and dark on their own. Use a theme when the tips
#' must look different from the page, or when the page has no bslib. Give the result to [use_hovercraft()] once, in the
#' page's UI, or to [tip_on()] for one tag, as `style =`.
#'
#' The roles are `bg` (the tip's fill), `text` (its words), `border` (its border, seen in forced-colours mode and in a
#' tip that stays open), `code_bg` (behind code), `pulse` (the colour of the glow around an item given
#' `pulse = TRUE`, see [tip_on()]), `radius` (the corner), `shadow` and `font`. Colours may be names, hex,
#' [grDevices::rgb()] output, `"rgba(0, 0, 0, 0.8)"` text or three numbers from 0 to 255. A value that is a CSS
#' variable, `"--team-blue"` or `"var(--team-blue)"`, is read by the browser where the page defines it; R cannot check
#' it. A theme can also be a [bslib::bs_theme()] or a plain list, see [tip_style()]. A role is given inside `light`
#' and `dark`; only `pulse` also has an argument of its own.
#'
#' A role set in `light` and not in `dark` is used in dark mode too, so a brand colour set once holds in both modes.
#'
#' `pulse` has no helper of its own and is not checked for contrast. A pulse with no `pulse` role keeps the accent
#' colour of the tip, as it always did. A `pulse` colour set farther out, on the page, beats the accent that a preset
#' on a nearer element brings with it, as a theme's accent does.
#'
#' To style the parts of a tip one by one, give `base = tip_base()` for the whole tip and a block helper for each
#' block: a [tip_font()] for `kicker`, `title`, `meta`, `text`, `label`, `value` and `foot`, and a [tip_box()] for
#' `heading`, `badge`, `code`, `output`, `more` and `buttons`. The roles are a short form of the same: `bg` is
#' `tip_base(fill = )`, `text`
#' is `tip_base(colour = )`, `border` is `tip_base(border = )`, `font` is `tip_base(family = )`, `radius` and `shadow`
#' are the same words in `tip_base()`, and `code_bg` is `code = tip_box(fill = )`. Give each one way, not both.
#' `tip_theme(text = )` is the text block, not the colour of the words: that is `tip_base(colour = )`.
#'
#' Add two themes with `+`: `tip_theme(...) + tip_theme(label = tip_font(colour = "#475569"))`. The right side wins
#' value by value, and a value it sets in one form (a role, or a helper) takes the place of the left side's value in
#' the other, in light and in dark. Each side is checked for contrast when it is made, so a side built alone may warn
#' about colours that are fine once the two are added (a label colour with no fill beside it, for example). Build the
#' colours in one `tip_theme()` call to avoid that, or silence the warning as shown below.
#'
#' The tip has a small arrow pointing at its tag. It takes the colour of the tip, so it is drawn only when the `bg` is
#' opaque: with a translucent `bg` (`"rgba(0, 0, 0, 0.8)"`) the tip has no arrow.
#'
#' @section Contrast warnings:
#' The words of a tip must be readable on its fill. For each mode, the `text` on the `bg` (and on the `code_bg`, if you
#' give one) is measured, and a ratio below 4.5:1, the usual level for text, gives a warning of class
#' `hc_warning_contrast`; the colours are kept. `tip_base(fill = , colour = )` are measured as `bg` and `text` are.
#' With the helpers, the `muted`, `link` and `accent` colours are measured on the tip's fill, and a block that sets its
#' words or its fill is measured too: its words on the fill behind them (its own fill, the heading's fill behind the
#' kicker, title and meta, else the tip's). Words a block leaves out are `muted` for `kicker`, `meta`, `label` and
#' `foot`, `accent` for `more` and `buttons`, the heading's words for the title, and else the tip's words. In a filled
#' heading, the kicker and meta take the heading's words before `muted`; their `muted` words are measured there even
#' when the theme does not name them.
#'
#' In [tip_style()] with a preset, the words a preset colours itself (its kicker or labels, say) are measured too where
#' the theme changes the fill behind them. So are the `muted`, `link` and `accent` colours of the preset itself, each
#' one the theme leaves out, on the fill the theme gives: the grey `muted` of a preset drawn on a dark `bg` can fail,
#' though the theme names no colour of its own. The warning names the colour, the fill and the ratio, and the colours
#' to give: `tip_theme(base = tip_base(muted = , link = , accent = ))`, the ones it names. A preset on its own fill is
#' not measured again.
#'
#' A role you leave out is taken to be what Bootstrap's default theme gives, a shade of the page: Bootstrap's tertiary
#' background with the page's text colour (a `#f8f8f8` fill with `#1d1f21` words in light mode, `#292d34` with
#' `#dee2e6` in dark mode). In [tip_style()] with a preset, a role you
#' leave out is taken from the preset, its code background included, and the theme is measured against it once. CSS
#' variables
#' cannot be measured and are skipped. A translucent `bg` is measured over the page's colour (white, or `#1d1f21` in
#' dark mode), and a translucent `code_bg` over the `bg`. Set `options(hovercraft.contrast_warnings = FALSE)` to turn
#' the warnings off, or
#' silence only them:
#' ```r
#' withCallingHandlers(
#'   tip_theme(light = list(bg = "#ffffff", text = "#dddddd")),
#'   hc_warning_contrast = function(w) invokeRestart("muffleWarning")
#' )
#' ```
#'
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param light,dark Named lists of roles, or `NULL`. Roles: `bg`, `text`, `border`, `code_bg`, `pulse`, `radius`,
#'   `shadow`, `font`. `radius` is a number of pixels, text of digits alone (also pixels), or a length such as
#'   `"0.5rem"`; `shadow` is CSS `box-shadow` text or
#'   `"none"`; `font` is CSS `font-family` text. Values may only hold letters, digits, spaces and
#'   `, . ' " ( ) # % _ + * -`.
#' @param pulse The colour of the pulse, as the `pulse` role of `light` and `dark` gives it, in a shorter way: one
#'   colour, used in light and in dark mode, or a light and dark pair such as `c(light = "#c026d3", dark = "#f0abfc")`
#'   (`c(light = , dark = )` works too). Give the colour one way, not both. `NULL` (the default) leaves it as the
#'   roles say, and without one the pulse keeps the accent colour.
#' @param mode `"auto"` (the default) follows the page: the `data-bs-theme` attribute that `input_dark_mode()` in
#'   bslib sets on the page, and with none, the visitor's own setting. `"light"` and `"dark"` use that mode whatever
#'   the page says. A tip is drawn at the page level, so a `data-bs-theme` on a smaller part of the page does not
#'   reach it.
#' @param base The whole tip and the colours its blocks share: a [tip_base()], or `NULL`.
#' @param heading,badge,code,output,more,buttons Blocks with a box: each a [tip_box()], or `NULL`. `heading` holds the
#'   title lines (`bleed = TRUE` takes its fill to the tip's edges, as a band), `badge` a [tip_badge()], `code` a code
#'   block, `output` a [tip_output()], `more` the More button, and `buttons` the pin, Close and page buttons.
#' @param kicker,title,meta,text,label,value,foot Blocks of words: each a [tip_font()], or `NULL`. `title` is the title
#'   line, `kicker` the line above it and `meta` the line under it (see [tip_title()]; both take `muted` with no colour
#'   of their own, also inside a filled heading; a heading that sets its own `colour` gives them that),
#'   `text` the words of the body, `label` and `value` a field's name and value, and `foot` the words at the foot of a
#'   template. `text` here is the block, not the `text` role of `light` and `dark`.
#'
#' @returns A `hc_tip_theme` object, to give as `style =` to [use_hovercraft()] or [tip_on()], or to
#'   [tip_style()]. Its fields are internal; pass the object on.
#' @family tooltips
#' @examples
#' tip_theme()
#' tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", radius = 8))
#' tip_theme(
#'   light = list(bg = "#1b3a6b", text = "#ffffff"),
#'   dark = list(bg = "#9ec5fe", text = "#0b1f3a"),
#'   mode = "auto"
#' )
#' tip_theme(light = list(bg = "--brand-blue", font = "Georgia, serif"))
#' tip_theme(light = list(pulse = "#c026d3"), dark = list(pulse = "#f0abfc"))
#' tip_theme(pulse = c(light = "#c026d3", dark = "#f0abfc"))
#' tip_theme(pulse = "#c026d3")
#' tip_theme(
#'   base = tip_base(
#'     fill = c(light = "#ffffff", dark = "#1e293b"),
#'     colour = c(light = "#0f172a", dark = "#f1f5f9")
#'   ),
#'   title = tip_font(weight = 700),
#'   code = tip_box(fill = c(light = "#f1f5f9", dark = "#0f172a"), radius = 4)
#' )
#' tip_theme(light = list(radius = 8)) + tip_theme(label = tip_font(case = "upper"))
#' @export
tip_theme <- function(
  ...,
  light = NULL,
  dark = NULL,
  pulse = NULL,
  mode = "auto",
  base = NULL,
  heading = NULL,
  kicker = NULL,
  title = NULL,
  meta = NULL,
  text = NULL,
  badge = NULL,
  label = NULL,
  value = NULL,
  code = NULL,
  output = NULL,
  foot = NULL,
  more = NULL,
  buttons = NULL
) {
  call <- rlang::current_env()
  tip_check_role_arguments(..., args = tip_formal_names(sys.function()), call = call)
  tip_check_dots(..., args = tip_formal_names(sys.function()), class = "hc_error_theme")
  tip_arg_list(light, "light", null_ok = TRUE, fix = "Give a named list of roles, or {.code NULL}.")
  tip_arg_list(dark, "dark", null_ok = TRUE, fix = "Give a named list of roles, or {.code NULL}.")
  given <- tip_pulse_colour(pulse, light, dark, call)
  light <- given$light
  dark <- given$dark
  tip_arg_string(mode, "mode")
  if (!mode %in% c("auto", "light", "dark")) {
    tip_theme_abort(
      c("{.arg mode} is {.val {mode}}.", i = "It is {.val auto}, {.val light} or {.val dark}."),
      call = call
    )
  }
  parts <- tip_theme_parts(call, call)
  theme <- new_tip_theme(
    tip_roles_clean(light, "light", call),
    tip_roles_clean(dark, "dark", call),
    mode,
    base = parts$base,
    blocks = parts$blocks,
    mode_given = !missing(mode)
  )
  tip_theme_check_overlap(theme, call)
  tip_theme_contrast(theme, call)
  theme
}

#' @param e1,e2 Two themes made by `tip_theme()`. In `e1 + e2`, `e2` wins value by value: each role, each property of
#'   the base and of each block. A block in both keeps what `e1` sets and `e2` leaves out. A colour that `e2`
#'   gives as one
#'   value is its light and its dark one, so `e1`'s dark value is not kept. `e2`'s `mode` wins when its
#'   call gave one.
#' @rdname tip_theme
#' @export
`+.hc_tip_theme` <- function(e1, e2) {
  call <- rlang::current_env()
  if (missing(e2) || !inherits(e1, "hc_tip_theme") || !inherits(e2, "hc_tip_theme")) {
    tip_theme_abort(
      c("{.code +} adds two themes.", i = "Give a {.fn tip_theme} on each side."),
      call = call
    )
  }
  e2 <- tip_theme_keep_light(e1, e2)
  left <- tip_theme_entries(e1)
  right <- tip_theme_entries(e2)
  # A value the right side sets in one form takes the place of the left side's value for it in any other form.
  for (entry in left) {
    other <- Filter(function(e) e$variable == entry$variable && e$group != entry$group, right)
    if (length(other)) {
      e1 <- tip_path_set(e1, entry$path, NULL)
    }
  }
  for (entry in right) {
    e1 <- tip_path_set(e1, entry$path, tip_path_get(e2, entry$path))
  }
  if (isTRUE(e2$mode_given)) {
    e1$mode <- e2$mode
    e1$mode_given <- TRUE
  }
  # A page's value stays the page's only while the result keeps it (tip_contrast_from_page()).
  e1$from_page <- utils::modifyList(e1$from_page %||% list(), e2$from_page %||% list())
  out <- tip_theme_tidy(e1)
  tip_theme_contrast(out, call)
  out
}

# `e2` with `e1`'s light value added wherever `e2` gives only the dark one, so that `+` doesn't take the light one away
# with it.
tip_theme_keep_light <- function(e1, e2) {
  left <- tip_theme_entries(e1)
  light_of <- function(variable) {
    for (entry in Filter(function(e) e$variable == variable, left)) {
      value <- tip_path_get(e1, entry$path)
      if (entry$group == "roles") {
        if (entry$path[[1]] == "light") {
          return(value)
        }
      } else if (is.null(names(value))) {
        return(value)
      } else if ("light" %in% names(value)) {
        return(value[["light"]])
      }
    }
    NULL
  }
  right <- tip_theme_entries(e2)
  lit <- unlist(lapply(right, function(e) {
    if (e$group == "roles" && e$path[[1]] == "light") e$variable
  }))
  for (entry in right) {
    value <- tip_path_get(e2, entry$path)
    dark_role <- entry$group == "roles" && entry$path[[1]] == "dark"
    dark_pair <- entry$group != "roles" && identical(names(value), "dark")
    if (!(dark_role && !entry$variable %in% lit) && !dark_pair) {
      next
    }
    light <- light_of(entry$variable)
    if (is.null(light)) {
      next
    }
    if (dark_role) {
      e2$light[[entry$path[[2]]]] <- light
    } else {
      e2 <- tip_path_set(e2, entry$path, c(light = light, value))
    }
  }
  e2
}

# A role's value in a mode: dark falls back to light, role by role.
tip_theme_roles <- function(theme, mode) {
  out <- theme$light
  if (mode == "dark") {
    out[names(theme$dark)] <- theme$dark
  }
  out
}

# Whether the contrast checks run: `options(hovercraft.contrast_warnings = FALSE)` turns them off. A value that is not
# TRUE or FALSE warns once and counts as TRUE, so a typo never switches the checks off. Every contrast check asks here.
tip_contrast_warnings_on <- function() {
  option <- getOption("hovercraft.contrast_warnings", TRUE)
  if (!isTRUE(option) && !isFALSE(option)) {
    tip_warn(
      "{.code options(hovercraft.contrast_warnings)} must be {.code TRUE} or {.code FALSE}; using {.code TRUE}.",
      class = "hc_warning_option",
      .frequency = "once",
      .frequency_id = "hc-contrast-option"
    )
    return(TRUE)
  }
  option
}

# The contrast rules of the engine's page contract (`presets_fields$contrast`): its `pairs`, each with the ratio it
# `needs`, and the shares of the tip's words the engine mixes for the quiet words (`quiet_share`) and for a code
# background the theme leaves out (`code_share`).
tip_contrast_rules <- function() tip_contract()$presets_fields$contrast

# The pairs of the contract that R measures, by the contract's names, and the one it cannot: the title's icon is set
# in a template (tip_title(icon = )), and a theme does not know whether a title has one. test-theme.R fails on a pair
# of the contract in neither list.
tip_contrast_measured <- c(
  "ink/bg",
  "quiet/bg",
  "ink/code_bg",
  "line/bg",
  "block/fill",
  "shared/bg",
  "focus/bg",
  "block-line/fill",
  "join_colour/bg"
)
tip_contrast_unmeasured <- "title-icon/fill"

# The ratio a pair of the contract needs, named as the contract names it ("ink/bg").
tip_contrast_needs <- function(pair) {
  hit <- Filter(function(p) identical(p$pair, pair), tip_contrast_rules()$pairs)
  hit[[1]]$needs
}

# `share` of the colour `ink` mixed over the opaque colour `under`, as the engine's `color-mix(in srgb, ink <share>,
# under)` gives it (`under` may be `transparent` in the engine, which is the ink at that alpha over what lies behind).
tip_contrast_mix <- function(ink, share, under) {
  front <- tip_channels(ink)
  tip_composite(paste0("rgba(", paste(front[1:3], collapse = ", "), ", ", share * front[[4]], ")"), under)
}

# A share as the percentage the messages say, written for a message that is formatted once more.
tip_share_said <- function(share) paste0(format(share * 100), "%%")

# Warns when a pair of colours the theme draws, in a mode it uses, is below the ratio the engine's contract gives that
# pair, one for words and a lower one for a mark such as an edge. One warning for each pair of colours, naming every
# mode it holds in. `assumed` gives the roles the theme leaves out: the tip a bslib page draws by default, or a preset's
# (tip_preset_assumed()). The pairs are the tip's own words on its fill and code background, then each block's words
# and each shared colour (tip_contrast_parts()), then the marks: the tip's edge, the focus ring and each block's edge
# (tip_contrast_marks()).
tip_theme_contrast <- function(theme, call, assumed = tip_assumed) {
  if (!tip_contrast_warnings_on()) {
    return(invisible())
  }
  found <- list()
  for (mode in if (theme$mode == "auto") c("light", "dark") else theme$mode) {
    found <- tip_contrast_roles(found, theme, mode, assumed)
    found <- tip_contrast_parts(found, theme, mode, assumed)
    found <- tip_contrast_marks(found, theme, mode, assumed)
  }
  for (pair in found) {
    ratio <- tip_contrast(pair$ink, pair$fill)
    if (ratio < pair$needs) {
      said <- sprintf(pair$said, paste(pair$modes, collapse = " and "), format(round(ratio, 2), nsmall = 2))
      hint <- pair$hint %||% sprintf("Text needs %s:1. The colours are kept; change one of them.", format(pair$needs))
      tip_warn(c(said, i = hint), class = "hc_warning_contrast", call = call)
    }
  }
  invisible()
}

# The advice under a warning for a preset's own colours on a fill the theme gives: give those colours, the ones the
# warning names, in the theme's base.
tip_preset_hint <- function(props) {
  paste0(
    "Text needs ",
    format(tip_contrast_needs("shared/bg")),
    ":1. The colours are kept; give ",
    paste(sprintf("{.field %s}", props), collapse = " and "),
    " in {.code tip_theme(base = tip_base(",
    paste(props, "= ", collapse = ", "),
    "))}, or change the fill."
  )
}

# A pair to measure, or one more mode for a pair found already. `pair` is the contract's name for it, which gives the
# ratio it needs; `said` is the message, with `%s` for the modes and for the ratio; `hint` replaces the usual advice
# under it.
tip_pair_add <- function(found, key, ink, fill, mode, said, hint = NULL, pair = "ink/bg") {
  needs <- tip_contrast_needs(pair)
  found[[key]] <- list(
    ink = ink,
    fill = fill,
    modes = c(found[[key]]$modes, mode),
    said = said,
    hint = hint,
    needs = needs
  )
  found
}

# The roles in a mode, with the base's fill, words and edge as the `bg`, `text` and `border` roles they are.
tip_contrast_role_values <- function(theme, mode) {
  roles <- tip_theme_roles(theme, mode)
  for (role in c("bg", "text", "border")) {
    value <- theme$base[[tip_role_prop(role)]]
    if (!is.null(value)) {
      roles[[role]] <- tip_mode_colour(value, mode)
    }
  }
  roles[!vapply(roles, is.null, NA)]
}

# The tip's words on its fill and on its code background, as roles measure them. A fill or words given with tip_base()
# are named by its arguments, and a colour the theme leaves out takes the words of the one it is measured with.
tip_contrast_roles <- function(found, theme, mode, assumed) {
  roles <- tip_contrast_role_values(theme, mode)
  if (!length(intersect(names(roles), c("bg", "text", "code_bg")))) {
    return(found)
  }
  helper <- Filter(function(role) !is.null(theme$base[[tip_role_prop(role)]]), c("bg", "text"))
  label <- function(role) {
    if (role %in% helper || (!role %in% names(roles) && length(helper))) tip_role_prop(role) else role
  }
  ink <- roles$text %||% assumed[[mode]][["text"]]
  # A translucent fill shows over the page of its mode, and a translucent code background over the fill.
  bg <- roles$bg %||% assumed[[mode]][["bg"]]
  if (!tip_is_var(bg)) {
    bg <- tip_composite(bg, tip_page[[mode]])
  }
  for (back in c("bg", "code_bg")) {
    # A block that sets its own words or fill is measured with them (tip_contrast_parts()), not as the role is.
    block <- Filter(function(block) identical(tip_fill_role(block), back), names(tip_theme_blocks()))
    if (length(block) && tip_block_measured(theme$blocks[[block]], mode)) {
      next
    }
    fill <- if (back == "bg") bg else roles$code_bg %||% as.list(assumed[[mode]])$code_bg
    if (!is.null(fill) && back == "code_bg" && !tip_is_var(fill) && !tip_is_var(bg)) {
      fill <- tip_composite(fill, bg)
    }
    if (is.null(fill) || tip_is_var(fill) || tip_is_var(ink)) {
      next
    }
    said <- sprintf(
      "In %%s mode the tip's {.field %s} {.code %s} on its {.field %s} {.code %s} has contrast %%s:1.",
      label("text"),
      ink,
      if (back == "bg") label("bg") else back,
      fill
    )
    found <- tip_pair_add(found, paste(back, ink, fill), ink, fill, mode, said, pair = paste0("ink/", back))
  }
  tip_contrast_derived(found, theme, mode, assumed, roles, ink, bg, label)
}

# The colours the engine mixes from the tip's words where the theme and the preset leave them out: the quiet words
# (labels and the other `muted` words) are the words mixed over the fill, and the code background is the words at a
# small share over the fill. Both shares are the contract's. They are measured only when the words pass on the fill:
# words that fail there are warned about already, and the same change mends the mixes.
tip_contrast_derived <- function(found, theme, mode, assumed, roles, ink, bg, label) {
  if (!any(c("bg", "text") %in% names(roles)) || tip_is_var(ink) || tip_is_var(bg)) {
    return(found)
  }
  if (tip_contrast(ink, bg) < tip_contrast_needs("ink/bg")) {
    return(found)
  }
  rules <- tip_contrast_rules()
  preset <- as.list(assumed[[mode]])
  if (is.null(tip_mode_colour(theme$base$muted, mode) %||% preset$muted)) {
    quiet <- tip_contrast_mix(ink, rules$quiet_share, bg)
    said <- sprintf(
      paste(
        "In %%s mode the quiet words {.code %s} (the {.field %s} at %s over the {.field %s})",
        "on the {.field %s} {.code %s} have contrast %%s:1."
      ),
      quiet,
      label("text"),
      tip_share_said(rules$quiet_share),
      label("bg"),
      label("bg"),
      bg
    )
    hint <- paste0(
      "Text needs ",
      format(tip_contrast_needs("quiet/bg")),
      ":1. Labels and other quiet words are mixed this way when no {.field muted} colour is given. The colours are ",
      "kept; give one in {.code tip_theme(base = tip_base(muted = ))}, or change the words or the fill."
    )
    found <- tip_pair_add(found, paste("quiet", quiet, bg), quiet, bg, mode, said, hint, pair = "quiet/bg")
  }
  code <- Filter(function(block) identical(tip_fill_role(block), "code_bg"), names(tip_theme_blocks()))
  measured <- length(code) && tip_block_measured(theme$blocks[[code]], mode)
  if (!measured && is.null(roles$code_bg %||% preset$code_bg)) {
    fill <- tip_contrast_mix(ink, rules$code_share, bg)
    said <- sprintf(
      paste(
        "In %%s mode the tip's {.field %s} {.code %s} on its code background {.code %s}",
        "(the {.field %s} at %s over the {.field %s}) has contrast %%s:1."
      ),
      label("text"),
      ink,
      fill,
      label("text"),
      tip_share_said(rules$code_share),
      label("bg")
    )
    hint <- paste0(
      "Text needs ",
      format(tip_contrast_needs("ink/code_bg")),
      ":1. The colours are kept; give a code background in {.code tip_theme(code = tip_box(fill = ))}, or change ",
      "the words or the fill."
    )
    found <- tip_pair_add(found, paste("code", ink, fill), ink, fill, mode, said, hint, pair = "ink/code_bg")
  }
  found
}

# Whether a block sets its own words or fill in a mode.
tip_block_measured <- function(x, mode) {
  colours <- c(x[c("colour", "fill")], x[["font"]]["colour"])
  any(vapply(colours, function(value) !is.null(value) && !is.null(tip_mode_colour(value, mode)), NA))
}

# Each shared colour on the tip's fill, and the words of each block that sets its words or its fill, on the fill
# behind them. Words a block leaves out are its shared colour, then the words of the block it sits in (the heading,
# for the title), then the tip's. The tip's own fill and words are measured above.
tip_contrast_parts <- function(found, theme, mode, assumed) {
  roles <- tip_contrast_role_values(theme, mode)
  words <- roles$text %||% assumed[[mode]][["text"]]
  fill <- tip_fill_over(roles$bg %||% assumed[[mode]][["bg"]], tip_page[[mode]])
  colour <- function(x, prop) if (!is.null(x[[prop]])) tip_mode_colour(x[[prop]], mode)
  said_words <- function(x) colour(x, "colour") %||% colour(x[["font"]], "colour")
  pairs <- list()
  pair <- function(key, ink, back, said, rule = "block/fill") {
    list(key = key, ink = ink, back = back, said = said, rule = rule)
  }
  drawn <- character()
  for (prop in names(Filter(function(p) isTRUE(p$contrast), tip_part_props))) {
    ink <- colour(theme$base, prop)
    said <- "In %%s mode the {.field %s} colour {.code %s} on the tip's fill {.code %s} has contrast %%s:1."
    pairs[[length(pairs) + 1L]] <- pair(prop, ink, fill, sprintf(said, prop, ink %||% "", fill %||% ""), "shared/bg")
    # A colour the theme leaves out stays the preset's, and it is drawn on the fill the theme gives (#382).
    if (is.null(ink) && !is.null(roles$bg) && !is.null(as.list(assumed[[mode]])[[prop]])) {
      drawn <- c(drawn, prop)
    }
  }
  # One pair for each colour the preset draws, naming every shared colour that has it (`accent` and `link` often do).
  inks <- vapply(drawn, function(prop) as.list(assumed[[mode]])[[prop]], "")
  for (ink in unique(inks)) {
    props <- drawn[inks == ink]
    said <- sprintf(
      "In %%s mode the preset's %s %s {.code %s} on the tip's fill {.code %s} %s contrast %%s:1.",
      paste(sprintf("{.field %s}", props), collapse = " and "),
      if (length(props) > 1L) "colours" else "colour",
      ink,
      fill %||% "",
      if (length(props) > 1L) "have" else "has"
    )
    pairs[[length(pairs) + 1L]] <- pair(paste(c("preset", props), collapse = " "), ink, fill, said, "shared/bg")
    pairs[[length(pairs)]]$hint <- tip_preset_hint(props)
  }
  # A block as it is drawn: what the theme says, over what the preset draws for the same block.
  shown <- function(name) {
    x <- as.list(theme$blocks[[name]])
    preset <- assumed$blocks[[name]]
    if (is.null(said_words(x))) {
      x$colour <- preset$colour
    }
    # A fill the theme gives for one mode only leaves the preset's in the other.
    if (is.null(colour(x, "fill"))) {
      x$fill <- preset$fill
    }
    x$bleed <- x$bleed %||% preset$bleed
    x
  }
  shared <- function(prop) colour(theme$base, prop) %||% as.list(assumed[[mode]])[[prop]]
  # A heading that bleeds to the tip's edges is a band under the corner buttons, so buttons with no fill of their own
  # are measured on the band, as the hovercraft tip engine's preset check does: their words, the accent, or the tip's.
  heading <- shown("heading")
  # A preset's chip gives the buttons the tip's own fill, so they are not on the band.
  on_band <- isTRUE(heading$bleed) && !is.null(colour(heading, "fill")) && !isTRUE(assumed$chip)
  # A kicker or meta in a filled heading is drawn in its own words, else the heading's, else `muted`, so it is measured
  # there whether or not the theme names it. One that takes the heading's words is measured as the heading is.
  quiet <- if (!is.null(colour(heading, "fill"))) c("kicker", "meta")
  # A block the preset colours itself is measured too where the theme changes the fill behind its words.
  moved <- Filter(
    function(name) {
      preset <- assumed$blocks[[name]]
      on <- tip_theme_blocks()[[name]]$on
      behind <- if (!is.null(on)) shown(on)
      if (is.null(preset$colour) || !is.null(preset$fill)) {
        FALSE
      } else if (!is.null(colour(behind, "fill"))) {
        !is.null(colour(theme$blocks[[on]], "fill"))
      } else {
        !is.null(roles$bg)
      }
    },
    intersect(names(assumed$blocks), names(tip_theme_blocks()))
  )
  blocks <- union(names(theme$blocks), c(quiet, moved, if (on_band) "buttons"))
  for (block in blocks) {
    set <- theme$blocks[[block]]
    x <- shown(block)
    info <- tip_theme_blocks()[[block]]
    banded <- on_band && identical(block, "buttons") && is.null(colour(x, "fill"))
    if (banded) {
      info$on <- "heading"
    }
    inside <- if (!is.null(info$on)) shown(info$on)
    ink <- said_words(x)
    back <- colour(x, "fill")
    # A block that sets neither its words nor its fill is drawn in colours measured elsewhere: a shared colour on the
    # tip's fill, or the words of the block it sits in.
    if (block %in% quiet) {
      ink <- ink %||% if (is.null(said_words(heading))) shared(info$words)
      if (is.null(ink)) {
        next
      }
    } else if (!block %in% moved && is.null(said_words(set)) && is.null(colour(set, "fill")) && !banded) {
      next
    }
    if (banded) {
      ink <- ink %||% shared(info$words) %||% words
    }
    where <- "its fill"
    if (is.null(back) && !is.null(inside)) {
      back <- colour(inside, "fill")
      where <- paste0("the {.field ", info$on, "} fill")
    }
    # Inside a heading that sets its own words, the kicker and meta take those, not `muted`.
    ink <- ink %||% said_words(inside)
    if (!is.null(info$words)) {
      ink <- ink %||% shared(info$words)
    }
    ink <- ink %||% words
    if (is.null(back)) {
      role <- tip_fill_role(block)
      back <- if (length(role)) roles[[role]] %||% as.list(assumed[[mode]])[[role]]
      where <- if (is.null(back)) "the tip's fill" else paste0("the tip's {.field ", role, "}")
    }
    back <- if (is.null(back)) fill else tip_fill_over(back, fill)
    said <- "In %%s mode the {.field %s} words {.code %s} on %s {.code %s} have contrast %%s:1."
    pairs[[length(pairs) + 1L]] <- pair(block, ink, back, sprintf(said, block, ink, where, back %||% ""))
  }
  for (p in pairs) {
    if (!is.null(p$ink) && !is.null(p$back) && !tip_is_var(p$ink)) {
      found <- tip_pair_add(found, paste(p$key, p$ink, p$back), p$ink, p$back, mode, p$said, p$hint, p$rule)
    }
  }
  found
}

# The marks, at the ratio the contract gives them: the tip's edge and its focus ring on the tip's fill, and each block's
# edge on what the block sits on, the tip's fill or, for the buttons over a bleeding heading, the heading's band. A mark
# the theme gives is measured; one the preset gives is measured where the theme changes the fill behind it. A focus
# ring left out is drawn in the tip's words, measured above, and an edge left out is the page's border.
tip_contrast_marks <- function(found, theme, mode, assumed) {
  roles <- tip_contrast_role_values(theme, mode)
  preset <- as.list(assumed[[mode]])
  fill <- tip_fill_over(roles$bg %||% preset$bg, tip_page[[mode]])
  colour <- function(x, prop) if (!is.null(x[[prop]])) tip_mode_colour(x[[prop]], mode)
  # A border read from a bslib theme is the page's own, which the engine draws there with no theme.
  page_edge <- !is.null(roles$border) && identical(roles$border, tip_contrast_from_page(theme, mode, "border"))
  # One row per mark: its name (`mine` goes before it when the theme gives it), the theme's colour and the preset's,
  # whether the theme changed the fill behind it, that fill, the contract's pair and the argument that sets the mark.
  mark <- function(name, own, kept, moved, back, where, rule, arg, what = "An edge", mine = "") {
    list(
      name = name,
      own = own,
      kept = kept,
      moved = moved,
      back = back,
      where = where,
      rule = rule,
      arg = arg,
      what = what,
      mine = mine
    )
  }
  marks <- list(
    mark(
      "{.field border}",
      if (!page_edge) roles$border,
      if (!page_edge) preset$border,
      !is.null(roles$bg),
      fill,
      "the tip's fill",
      "line/bg",
      "base = tip_base(border = )",
      mine = "tip's "
    ),
    mark(
      "{.field focus} ring",
      colour(theme$base, "focus"),
      preset$focus,
      !is.null(roles$bg),
      fill,
      "the tip's fill",
      "focus/bg",
      "base = tip_base(focus = )",
      what = "A focus ring"
    )
  )
  # The buttons over a heading that bleeds to the tip's edges sit on its band, unless a chip gives them the tip's fill.
  heading <- colour(theme$blocks$heading, "fill")
  band <- heading %||% colour(assumed$blocks$heading, "fill")
  bleed <- theme$blocks$heading$bleed %||% assumed$blocks$heading$bleed
  on_band <- isTRUE(bleed) && !is.null(band) && !isTRUE(assumed$chip)
  boxes <- names(Filter(function(block) identical(block$helper, "rect"), tip_theme_blocks()))
  for (block in intersect(boxes, union(names(theme$blocks), names(assumed$blocks)))) {
    banded <- on_band && identical(block, "buttons")
    marks[[length(marks) + 1L]] <- mark(
      sprintf("{.field %s} edge", block),
      colour(theme$blocks[[block]], "border"),
      colour(assumed$blocks[[block]], "border"),
      if (banded) !is.null(heading) else !is.null(roles$bg),
      if (banded) tip_fill_over(band, fill) else fill,
      if (banded) "the {.field heading} fill" else "the tip's fill",
      "block-line/fill",
      sprintf("%s = tip_box(border = )", block)
    )
  }
  for (m in marks) {
    own <- !is.null(m$own)
    ink <- if (own) {
      m$own
    } else if (m$moved) {
      m$kept
    }
    if (is.null(ink) || is.null(m$back) || tip_is_var(ink)) {
      next
    }
    said <- sprintf(
      "In %%s mode the %s%s {.code %s} on %s {.code %s} has contrast %%s:1.",
      if (own) m$mine else "preset's ",
      m$name,
      ink,
      m$where,
      m$back
    )
    hint <- sprintf(
      "%s needs %s:1. The colours are kept; %s {.code tip_theme(%s)}%s.",
      m$what,
      format(tip_contrast_needs(m$rule)),
      if (own) "change" else "give",
      m$arg,
      if (own) " or the fill" else ", or change the fill"
    )
    found <- tip_pair_add(found, paste(m$rule, m$name, ink, m$back), ink, m$back, mode, said, hint, m$rule)
  }
  found
}

# A role a bslib theme gave from its page (new_tip_theme()'s `from_page`), in a mode: dark falls back to light.
tip_contrast_from_page <- function(theme, mode, role) {
  page <- as.list(theme$from_page$light)
  if (mode == "dark") {
    page[names(theme$from_page$dark)] <- theme$from_page$dark
  }
  page[[role]]
}

# What `x` shows as over `under`: itself when it is opaque, else laid over `under`. NULL when either is a CSS variable,
# which R cannot measure.
tip_fill_over <- function(x, under) {
  if (is.null(x) || tip_is_var(x)) {
    return(NULL)
  }
  if (tip_channels(x)[[4]] == 1) {
    return(tip_colour(x))
  }
  if (is.null(under) || tip_is_var(under)) NULL else tip_composite(x, under)
}

# The theme as CSS text, for the tags under `scope`: the light variables (roles, base, blocks) on `scope`, and the dark
# ones that differ under data-bs-theme="dark" (and under the visitor's own dark setting when the page names no theme).
# A page's theme is scoped to `body`, never `:root`: the engine takes a variable it finds on the page's root as
# inherited, so a page preset would overwrite a theme written there. A tag's theme is scoped to the tag's own marker.
tip_theme_css <- function(theme, scope = "body") {
  declare <- function(vars) paste(if (length(vars)) paste0("  ", names(vars), ": ", vars, ";"), collapse = "\n")
  block <- function(selector, body) if (nzchar(body)) paste0(selector, " {\n", body, "\n}\n") else ""
  light <- tip_badge_own(tip_theme_vars(theme, "light"))
  dark <- tip_badge_own(tip_theme_vars(theme, "dark"))
  differs <- dark[is.na(light[names(dark)]) | dark != light[names(dark)]]
  # The engine reads the page's mode from the root or the body, so the dark rule matches both.
  dark_scope <- paste0("[data-bs-theme=\"dark\"] ", scope)
  if (identical(scope, "body")) {
    dark_scope <- paste0(dark_scope, ", body[data-bs-theme=\"dark\"]")
  }
  switch(
    theme$mode,
    light = block(scope, declare(light)),
    dark = block(scope, declare(dark)),
    paste0(
      block(scope, declare(light)),
      block(dark_scope, declare(differs)),
      if (length(differs)) {
        paste0(
          "@media (prefers-color-scheme: dark) {\n",
          block(paste0(":root:not([data-bs-theme]) ", scope), declare(differs)),
          "}\n"
        )
      }
    )
  )
}

# `vars` with the badge block's colours once more under the names status.css reads, which no preset sets.
tip_badge_own <- function(vars) {
  prefix <- tip_names()$prefix
  public <- paste0("--", prefix, "-tip-badge-", c("bg", "ink", "line"))
  own <- vars[intersect(public, names(vars))]
  names(own) <- sub("-tip-badge-", "-badge-own-", names(own), fixed = TRUE)
  c(vars, own)
}

# A theme's variables in a mode, as a named character vector (variable to value): the roles, then the base and the
# blocks, then the CSS variables set as given. Dark falls back to light value by value.
tip_theme_vars <- function(theme, mode) {
  prefix <- tip_names()$prefix
  roles <- tip_theme_roles(theme, mode)
  names(roles) <- vapply(names(roles), function(role) paste0("--", prefix, "-", tip_roles[[role]]), "")
  c(unlist(roles), tip_parts_vars(theme, mode), unlist(theme$tokens)) %||% character()
}

# A font that is a bslib variable (a Bootswatch theme's `var(--bs-font-sans-serif)`) gets a fallback: a page with no
# bslib does not define the variable, and the browser would draw its default serif font.
tip_font_fallback <- function(x) {
  if (is.null(x) || !tip_is_var(x)) {
    return(x)
  }
  sub("[[:space:]]*\\)$", ", system-ui, sans-serif)", tip_var(x))
}

# Whether bslib is installed and new enough to read a theme's variables.
tip_has_bslib <- function() {
  requireNamespace("bslib", quietly = TRUE) && utils::packageVersion("bslib") >= "0.6.0"
}

# `share` of the colour `ink` laid over the colour `page`, as #rrggbb, or NULL when either is not a colour R can read
# (a CSS variable, say). The engine's own fallback for a page with no tertiary background is the same: 8% ink on the
# page.
tip_page_shade <- function(ink, page, share = 0.08) {
  if (is.null(ink) || is.null(page) || tip_is_var(ink) || tip_is_var(page)) {
    return(NULL)
  }
  front <- tip_channels(ink)[1:3]
  tip_composite(paste0("rgba(", paste(front, collapse = ", "), ", ", share, ")"), page)
}

# The colours, corner and font of a bslib theme, as roles. The tip is a shade of the page, as the engine's default is:
# its fill is the theme's tertiary background (`body-tertiary-bg`; a mix of 8% of the text colour over the page's
# background when the theme has none) and its words the theme's text colour, in each mode.
tip_theme_from_bslib <- function(x, call) {
  if (!tip_has_bslib()) {
    tip_theme_abort(
      c("A {.fn bslib::bs_theme} needs bslib 0.6.0 or later.", i = "Install it, or give {.fn tip_theme} the roles."),
      call = call
    )
  }
  names <- c(
    "body-bg",
    "body-color",
    "body-tertiary-bg",
    "border-color",
    "border-radius",
    "font-family-base",
    "body-bg-dark",
    "body-color-dark",
    "body-tertiary-bg-dark",
    "border-color-dark"
  )
  vars <- as.list(bslib::bs_get_variables(x, names))
  vars <- lapply(vars, function(v) if (is.null(v) || is.na(v)) NULL else v)
  read <- function(role, value) {
    if (is.null(value)) {
      return(NULL)
    }
    got <- tryCatch(
      tip_role_value(value, role, "theme", call),
      hc_error_theme = function(e) NULL
    )
    if (is.null(got)) {
      tip_warn(
        c(
          "The bslib value {.val {value}} for the {.field {role}} role could not be read.",
          i = "That role keeps what the page gives."
        ),
        class = "hc_warning_theme",
        call = call
      )
    }
    got
  }
  keep <- function(roles) roles[!vapply(roles, is.null, NA)]
  # The fill: the tertiary background, else a shade of the page made from the words and the page's background.
  shade <- function(fill, ink, page) {
    read("bg", vars[[fill]]) %||% tip_page_shade(ink, read("bg", vars[[page]]))
  }
  light_ink <- read("text", vars[["body-color"]])
  dark_ink <- read("text", vars[["body-color-dark"]])
  light <- keep(list(
    bg = shade("body-tertiary-bg", light_ink, "body-bg"),
    text = light_ink,
    border = read("border", vars[["border-color"]]),
    radius = read("radius", vars[["border-radius"]]),
    font = read("font", tip_font_fallback(vars[["font-family-base"]]))
  ))
  dark <- keep(list(
    bg = shade("body-tertiary-bg-dark", dark_ink, "body-bg-dark"),
    text = dark_ink,
    border = read("border", vars[["border-color-dark"]])
  ))
  # Bootstrap's border colour is a divider, often under 3:1 on the tertiary background, and the engine draws it as the
  # tip's edge on that page anyway; the edge is measured once a theme gives one of its own.
  from_page <- list(light = light["border"], dark = dark["border"])
  theme <- new_tip_theme(light, dark, "auto", from_page = lapply(from_page, function(x) Filter(Negate(is.null), x)))
  tip_theme_contrast(theme, call)
  theme
}

# Every accepted form of a theme as one object: NULL (the page's own variables), a tip_theme(), a bslib theme, or a
# named list (roles for both modes, or CSS variables set as given).
tip_as_theme <- function(x, call = rlang::caller_env()) {
  if (is.null(x) || inherits(x, "hc_tip_theme")) {
    return(x)
  }
  if (inherits(x, "bs_theme")) {
    return(tip_theme_from_bslib(x, call))
  }
  if (!is.list(x) || (length(x) && (is.null(names(x)) || anyNA(names(x)) || anyDuplicated(names(x))))) {
    tip_theme_abort(
      c(
        "{.arg theme} is not a theme.",
        i = "Give {.fn tip_theme}, a {.fn bslib::bs_theme}, or a named list of roles or CSS variables."
      ),
      call = call
    )
  }
  if (!length(x)) {
    return(new_tip_theme())
  }
  tokens <- startsWith(names(x), "--")
  if (any(tokens) && !all(tokens)) {
    tip_theme_abort(
      c(
        "{.arg theme} mixes roles and CSS variables: {.val {names(x)}}.",
        i = "Use roles (such as {.val bg}) or CSS variables (names that start with {.val --}), not both."
      ),
      call = call
    )
  }
  if (all(tokens)) {
    return(tip_theme_tokens(x, call))
  }
  roles <- tip_roles_clean(x, "theme", call)
  theme <- new_tip_theme(roles)
  tip_theme_contrast(theme, call)
  theme
}

# CSS variables set as given, for both modes.
tip_theme_tokens <- function(x, call) {
  tip_check_named_part(x, "variables", call)
  bad <- names(x)[!grepl("^--[A-Za-z][A-Za-z0-9_-]*$", names(x))]
  if (length(bad)) {
    tip_theme_abort("{.val {bad}} {?is/are} not a CSS variable name.", call = call)
  }
  values <- lapply(names(x), function(name) {
    value <- x[[name]]
    got <- if (tip_is_var(value)) tip_var(value) else tip_colour(value) %||% tip_length(value) %||% tip_css_text(value)
    if (is.null(got)) {
      tip_theme_abort(
        c(
          "The value of {.val {name}} is not valid: {.val {paste(format(value), collapse = ' ')}}.",
          i = paste0(
            "Give a colour, a length or other short CSS text ",
            "(letters, digits, spaces and , . ' \" ( ) # % _ + * - only)."
          )
        ),
        call = call
      )
    }
    got
  })
  new_tip_theme(tokens = stats::setNames(values, names(x)))
}

#' @export
format.hc_tip_theme <- function(x, ...) {
  tokens <- if (length(x$tokens)) {
    paste0("<tip theme, CSS variables: ", paste0(names(x$tokens), " = ", unlist(x$tokens), collapse = ", "), ">")
  }
  args <- list()
  for (field in c("light", "dark")) {
    if (length(x[[field]])) {
      args[[field]] <- as.call(c(list(quote(list)), x[[field]]))
    }
  }
  if (!identical(x$mode, "auto")) {
    args$mode <- x$mode
  }
  if (!is.null(x$base)) {
    args$base <- tip_part_call(x$base, "base")
  }
  for (block in names(x$blocks)) {
    args[[block]] <- tip_part_call(x$blocks[[block]], tip_theme_blocks()[[block]]$helper)
  }
  if (!is.null(tokens) && !length(args)) {
    return(tokens)
  }
  paste(c(tip_deparse(as.call(c(list(as.name("tip_theme")), args))), tokens), collapse = " + ")
}

#' @export
print.hc_tip_theme <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
