use alacritty_terminal::vte::ansi::{Color, NamedColor, Rgb};
use emacs::{Env, Result};
use std::str::FromStr;

emacs::use_functions! {
    color_name_to_rgb
    face_background
    face_foreground
    nth
}

emacs::use_symbols! {
    ansi_color_black
    ansi_color_blue
    ansi_color_bright_black
    ansi_color_bright_blue
    ansi_color_bright_cyan
    ansi_color_bright_green
    ansi_color_bright_magenta
    ansi_color_bright_red
    ansi_color_bright_white
    ansi_color_bright_yellow
    ansi_color_cyan
    ansi_color_green
    ansi_color_magenta
    ansi_color_red
    ansi_color_white
    ansi_color_yellow
    bold_sym => "bold"
    cursor_face => "cursor"
    default_face => "default"
}

/// Convert a color to a Rgb value if possible
pub(crate) fn to_emacs_color_rgb(env: &Env, color: Color, fg: bool) -> Result<Option<Rgb>> {
    let mut color_name = to_emacs_color(env, color, fg)?;
    if color_name == "unspecified-fg" {
        color_name = face_color(env, default_face, true)?;
    }
    if color_name == "unspecified-bg" {
        color_name = face_color(env, default_face, false)?;
    }
    if color_name.starts_with("#")
        && let Ok(rgb) = Rgb::from_str(&color_name)
    {
        return Ok(Some(rgb));
    }

    let rgb_list = env.call(color_name_to_rgb, (color_name,))?;
    if let (Ok(r), Ok(g), Ok(b)) = (
        env.call(nth, (0, rgb_list))?.into_rust::<f64>(),
        env.call(nth, (1, rgb_list))?.into_rust::<f64>(),
        env.call(nth, (2, rgb_list))?.into_rust::<f64>(),
    ) {
        return Ok(Some(Rgb {
            r: (r * 255.0) as u8,
            g: (g * 255.0) as u8,
            b: (b * 255.0) as u8,
        }));
    }

    Ok(None)
}

/// Transform a color index from a ColorRequest into a NamedColor, if
/// possible.
pub(crate) fn named_color_for_color_request(index: usize) -> Option<NamedColor> {
    match index {
        0 => Some(NamedColor::Black),
        1 => Some(NamedColor::Red),
        2 => Some(NamedColor::Green),
        3 => Some(NamedColor::Yellow),
        4 => Some(NamedColor::Blue),
        5 => Some(NamedColor::Magenta),
        6 => Some(NamedColor::Cyan),
        7 => Some(NamedColor::White),
        8 => Some(NamedColor::BrightBlack),
        9 => Some(NamedColor::BrightRed),
        10 => Some(NamedColor::BrightGreen),
        11 => Some(NamedColor::BrightYellow),
        12 => Some(NamedColor::BrightBlue),
        13 => Some(NamedColor::BrightMagenta),
        14 => Some(NamedColor::BrightCyan),
        15 => Some(NamedColor::BrightWhite),
        256 => Some(NamedColor::Foreground),
        257 => Some(NamedColor::Background),
        258 => Some(NamedColor::Cursor),
        259 => Some(NamedColor::DimBlack),
        260 => Some(NamedColor::DimRed),
        261 => Some(NamedColor::DimGreen),
        262 => Some(NamedColor::DimYellow),
        263 => Some(NamedColor::DimBlue),
        264 => Some(NamedColor::DimMagenta),
        265 => Some(NamedColor::DimCyan),
        266 => Some(NamedColor::DimWhite),
        267 => Some(NamedColor::BrightForeground),
        268 => Some(NamedColor::DimForeground),
        _ => None,
    }
}

/// Convert a vte::Color to an emacs color, as a string.
///
/// The color is usually a RGB value starting with #, but it can also
/// be a color name, `unspecified-bg` or `unspecified-fg`.
pub(crate) fn to_emacs_color(env: &Env, color: Color, fg: bool) -> Result<String> {
    Ok(match color {
        Color::Named(NamedColor::Black | NamedColor::DimBlack) | Color::Indexed(0) => {
            face_color(env, ansi_color_black, fg)?
        }
        Color::Named(NamedColor::Red | NamedColor::DimRed) | Color::Indexed(1) => {
            face_color(env, ansi_color_red, fg)?
        }
        Color::Named(NamedColor::Green | NamedColor::DimGreen) | Color::Indexed(2) => {
            face_color(env, ansi_color_green, fg)?
        }
        Color::Named(NamedColor::Yellow | NamedColor::DimYellow) | Color::Indexed(3) => {
            face_color(env, ansi_color_yellow, fg)?
        }
        Color::Named(NamedColor::Blue | NamedColor::DimBlue) | Color::Indexed(4) => {
            face_color(env, ansi_color_blue, fg)?
        }
        Color::Named(NamedColor::Magenta | NamedColor::DimMagenta) | Color::Indexed(5) => {
            face_color(env, ansi_color_magenta, fg)?
        }
        Color::Named(NamedColor::Cyan | NamedColor::DimCyan) | Color::Indexed(6) => {
            face_color(env, ansi_color_cyan, fg)?
        }
        Color::Named(NamedColor::White | NamedColor::DimWhite) | Color::Indexed(7) => {
            face_color(env, ansi_color_white, fg)?
        }
        Color::Named(NamedColor::BrightBlack) | Color::Indexed(8) => {
            face_color(env, ansi_color_bright_black, fg)?
        }
        Color::Named(NamedColor::BrightRed) | Color::Indexed(9) => {
            face_color(env, ansi_color_bright_red, fg)?
        }
        Color::Named(NamedColor::BrightGreen) | Color::Indexed(10) => {
            face_color(env, ansi_color_bright_green, fg)?
        }
        Color::Named(NamedColor::BrightYellow) | Color::Indexed(11) => {
            face_color(env, ansi_color_bright_yellow, fg)?
        }
        Color::Named(NamedColor::BrightBlue) | Color::Indexed(12) => {
            face_color(env, ansi_color_bright_blue, fg)?
        }
        Color::Named(NamedColor::BrightMagenta) | Color::Indexed(13) => {
            face_color(env, ansi_color_bright_magenta, fg)?
        }
        Color::Named(NamedColor::BrightCyan) | Color::Indexed(14) => {
            face_color(env, ansi_color_bright_cyan, fg)?
        }
        Color::Named(NamedColor::BrightWhite) | Color::Indexed(15) => {
            face_color(env, ansi_color_bright_white, fg)?
        }
        Color::Named(
            NamedColor::Foreground | NamedColor::BrightForeground | NamedColor::DimForeground,
        ) => face_color(env, default_face, true)?,
        Color::Named(NamedColor::Background) => face_color(env, default_face, false)?,
        Color::Named(NamedColor::Cursor) => face_color(env, cursor_face, fg)?,
        Color::Spec(rgb) => format!("#{0:02x}{1:02x}{2:02x}", rgb.r, rgb.g, rgb.b),
        Color::Indexed(code) => {
            // indexed_to_rgb must return a value, as code 0 - 15 are handled above
            indexed_to_rgb(code).unwrap()
        }
    })
}

/// Convert an ANSI color code >= 16 to a RGB value.
///
/// Return None if the code is unsupported.
fn indexed_to_rgb(code: u8) -> Option<String> {
    if (16..=231).contains(&code) {
        // [16-231] 6x6x6 color cube
        fn cube6_level(v: u8) -> u8 {
            if v == 0 { 0 } else { v * 40 + 55 }
        }

        let mut v = code - 16;
        let red = cube6_level(v / 36);
        v %= 36;
        let green = cube6_level(v / 6);
        v %= 6;
        let blue = cube6_level(v);

        Some(format!("#{red:02x}{green:02x}{blue:02x}"))
    } else if code >= 232 {
        // [232-255] grayscale
        let gray = (code - 232) * 10 + 8;

        Some(format!("#{gray:02x}{gray:02x}{gray:02x}"))
    } else {
        None
    }
}

/// Get the color of a specific Emacs face, to be used in a color spec.
///
/// This is usually, but not always a RGB code starting with #.
fn face_color(env: &Env, face: &emacs::OnceGlobalRef, fg: bool) -> Result<String> {
    let hex: String = env
        .call(
            if fg { face_foreground } else { face_background },
            (face, (), default_face),
        )?
        .into_rust()?;
    Ok(hex)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn indexed_to_rgb_handpicked() {
        // cornflower blue
        assert_eq!(Some("#5f87ff"), indexed_to_rgb(69).as_deref());

        // dark sea green 2 light
        assert_eq!(Some("#afffaf"), indexed_to_rgb(157).as_deref());

        // grey15
        assert_eq!(Some("#262626"), indexed_to_rgb(235).as_deref());

        // grey85
        assert_eq!(Some("#dadada"), indexed_to_rgb(253).as_deref());
    }

    #[test]
    fn indexed_to_rgb_unsupported() {
        for code in 0..16 {
            assert_eq!(None, indexed_to_rgb(code));
        }
    }

    #[test]
    fn indexed_to_rgb_colors() {
        for red in 0..6 {
            for green in 0..6 {
                for blue in 0..6 {
                    let code = 16 + (red * 36) + (green * 6) + blue;
                    let r = if red != 0 { red * 40 + 55 } else { 0 };
                    let g = if green != 0 { green * 40 + 55 } else { 0 };
                    let b = if blue != 0 { blue * 40 + 55 } else { 0 };
                    assert_eq!(
                        Some(format!("#{r:02x}{g:02x}{b:02x}")),
                        indexed_to_rgb(code),
                        "({red}, {green}, {blue})"
                    );
                }
            }
        }
    }

    #[test]
    fn indexed_to_rgb_grayscale() {
        for gray in 0..24 {
            let level = gray * 10 + 8;
            let code = 232 + gray;
            assert_eq!(
                Some(format!("#{level:02x}{level:02x}{level:02x}")),
                indexed_to_rgb(code),
                "gray: {gray}"
            );
        }
    }
}
