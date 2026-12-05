//! Configuration loader for clap integration
//!
//! Provides trait for loading ggen.toml into clap applications

use crate::config_clap::error::{ConfigClapError, Result};
use ggen_config::config_lib::GgenConfig;
use std::path::Path;

/// Trait for loading ggen.toml configuration into clap types
pub trait LoadConfigFromGgenToml: Sized {
    /// Load configuration from ggen.toml
    ///
    /// # Errors
    /// Returns error if file cannot be read or parsed
    fn from_ggen_toml<P: AsRef<Path>>(path: P) -> Result<Self>;

    /// Merge with CLI arguments (CLI takes precedence)
    fn merge_with_cli(self, cli_args: Self) -> Self;
}

/// Load ggen.toml configuration
///
/// # Errors
/// Returns error if file cannot be read or parsed
pub fn load_ggen_config<P: AsRef<Path>>(path: P) -> Result<GgenConfig> {
    let config_str = std::fs::read_to_string(path.as_ref())
        .map_err(|e| ConfigClapError::LoadError(format!("Failed to read ggen.toml: {e}")))?;

    let config: GgenConfig = star_toml::from_str(&config_str)
        .map_err(|e| ConfigClapError::ParseError(format!("Failed to parse ggen.toml: {e}")))?;

    Ok(config)
}

/// Expand environment variables in a string
///
/// Replaces ${VAR} and $VAR patterns with environment variable values
#[must_use]
pub fn expand_env_vars(input: &str) -> String {
    let mut out = String::with_capacity(input.len());
    let mut i = 0;
    while i < input.len() {
        // Copy the literal run up to the next '$' ('$' is ASCII, so `next` is a char boundary).
        let next = input[i..].find('$').map_or(input.len(), |k| i + k);
        out.push_str(&input[i..next]);
        i = next;
        if i >= input.len() {
            break;
        }
        let after = &input[i + 1..];
        if let Some(braced) = after.strip_prefix('{') {
            match braced.find('}') {
                Some(end) => {
                    let name = &braced[..end];
                    let token_len = end + 3; // "${" + name + "}"
                    match std::env::var(name) {
                        Ok(value) => out.push_str(&value),
                        Err(_) => out.push_str(&input[i..i + token_len]),
                    }
                    i += token_len;
                }
                None => {
                    out.push_str(&input[i..]);
                    break;
                }
            }
        } else if after.chars().next().is_some_and(char::is_alphabetic) {
            let len = after
                .char_indices()
                .find(|(_, c)| !(c.is_alphanumeric() || *c == '_'))
                .map_or(after.len(), |(k, _)| k);
            let name = &after[..len];
            match std::env::var(name) {
                Ok(value) => out.push_str(&value),
                Err(_) => out.push_str(&input[i..i + 1 + len]),
            }
            i += 1 + len;
        } else {
            out.push('$');
            i += 1;
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serial_test::serial;
    use std::env;

    /// Saves the prior value of an env var on construction and restores it
    /// (or removes it if previously unset) on Drop.
    struct EnvVarGuard {
        key: &'static str,
        previous: Option<std::ffi::OsString>,
    }

    impl EnvVarGuard {
        fn set(key: &'static str, value: &str) -> Self {
            let previous = env::var_os(key);
            env::set_var(key, value);
            Self { key, previous }
        }
    }

    impl Drop for EnvVarGuard {
        fn drop(&mut self) {
            match &self.previous {
                None => env::remove_var(self.key),
                Some(v) => env::set_var(self.key, v),
            }
        }
    }

    #[test]
    #[serial(TEST_VAR)]
    fn test_expand_env_vars_non_ascii_prefix() {
        let _g = EnvVarGuard::set("HOME_X", "/h");
        assert_eq!(expand_env_vars("é$HOME_X"), "é/h");
        assert_eq!(expand_env_vars("日本${HOME_X}é"), "日本/hé");
        assert_eq!(
            expand_env_vars("é$NO_SUCH_VAR_W240 ü"),
            "é$NO_SUCH_VAR_W240 ü"
        );
        assert_eq!(expand_env_vars("é${unterminated"), "é${unterminated");
    }

    #[test]
    #[serial(TEST_VAR)]
    fn test_expand_env_vars_dollar_brace() {
        let _guard = EnvVarGuard::set("TEST_VAR", "test_value");
        let input = "Path: ${TEST_VAR}/output";
        let result = expand_env_vars(input);
        assert_eq!(result, "Path: test_value/output");
    }

    #[test]
    #[serial(USER)]
    fn test_expand_env_vars_dollar() {
        let _guard = EnvVarGuard::set("USER", "testuser");
        let input = "Home: /home/$USER";
        let result = expand_env_vars(input);
        assert_eq!(result, "Home: /home/testuser");
    }

    #[test]
    fn test_expand_env_vars_missing() {
        let input = "Path: ${NONEXISTENT_VAR}/output";
        let result = expand_env_vars(input);
        // Should leave unexpanded if variable doesn't exist
        assert!(result.contains("${NONEXISTENT_VAR}") || result == input);
    }

    #[test]
    fn test_load_missing_config() {
        let result = load_ggen_config("/nonexistent/ggen.toml");
        assert!(result.is_err());
        assert!(matches!(result, Err(ConfigClapError::LoadError(_))));
    }
}
