//! Multi-Provider Comparison Example
//!
//! Compare responses from Ollama qwen3-coder:30b with other providers
//! (if API keys are configured) for the same coding question — queried
//! concurrently (tokio::JoinSet) instead of sequentially, since each
//! provider call is independent. Wall time is bounded by the slowest
//! provider rather than the sum of all of them.
//!
//! Usage:
//!   cargo run --example genai_multi_provider_compare

use genai::chat::{ChatMessage, ChatOptions, ChatRequest};
use genai::Client;
use std::time::Instant;
use tokio::task::JoinSet;

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let question =
        "Write a Rust function that calculates the Fibonacci sequence recursively with memoization";

    let models: Vec<(&str, &str)> = vec![
        ("qwen3-coder:30b", ""), // Ollama - no API key needed
        ("gpt-4o-mini", "OPENAI_API_KEY"),
        ("claude-3-haiku-20240307", "ANTHROPIC_API_KEY"),
        ("gemini-2.0-flash", "GEMINI_API_KEY"),
    ];

    let chat_req = ChatRequest::new(vec![
        ChatMessage::system("You are an expert Rust programmer. Provide concise, working code."),
        ChatMessage::user(question),
    ]);

    let client = Client::default();
    let chat_options = ChatOptions::default()
        .with_temperature(0.7)
        .with_max_tokens(1024);

    println!("========================================");
    println!("  Multi-Provider Comparison (concurrent)");
    println!("========================================");
    println!("Question: {}", question);
    println!();

    enum Outcome {
        Skipped,
        Ok {
            duration: std::time::Duration,
            text: String,
            prompt_tokens: i32,
            completion_tokens: i32,
            total_tokens: i32,
        },
        Err(String),
    }

    let mut set: JoinSet<(usize, &'static str, Outcome)> = JoinSet::new();
    let mut queried = 0usize;

    for (idx, (model, env_key)) in models.iter().enumerate() {
        let model: &'static str = model;
        // Skip if API key required but not set — decided up front so we
        // don't spawn dead work.
        if !env_key.is_empty() && std::env::var(env_key).is_err() {
            println!("⏭️  Skipping {} (no {} set)", model, env_key);
            set.spawn(async move { (idx, model, Outcome::Skipped) });
            continue;
        }

        queried += 1;
        let client = client.clone();
        let chat_req = chat_req.clone();
        let chat_options = chat_options.clone();

        set.spawn(async move {
            let start = Instant::now();
            let outcome = match client
                .exec_chat(model, chat_req, Some(&chat_options))
                .await
            {
                Ok(chat_res) => {
                    let duration = start.elapsed();
                    if let Some(text) = chat_res.first_text() {
                        let usage = &chat_res.usage;
                        Outcome::Ok {
                            duration,
                            text: text.to_string(),
                            prompt_tokens: usage.prompt_tokens.unwrap_or(0),
                            completion_tokens: usage.completion_tokens.unwrap_or(0),
                            total_tokens: usage.total_tokens.unwrap_or(0),
                        }
                    } else {
                        Outcome::Ok {
                            duration,
                            text: "(no response)".to_string(),
                            prompt_tokens: 0,
                            completion_tokens: 0,
                            total_tokens: 0,
                        }
                    }
                }
                Err(e) => Outcome::Err(e.to_string()),
            };
            (idx, model, outcome)
        });
    }

    println!("⚡ Querying {} provider(s) concurrently...", queried);

    let mut results = Vec::with_capacity(models.len());
    while let Some(joined) = set.join_next().await {
        results.push(joined?);
    }
    results.sort_by_key(|(idx, ..)| *idx);

    for (_, model, outcome) in results {
        match outcome {
            Outcome::Skipped => continue,
            Outcome::Ok {
                duration,
                text,
                prompt_tokens,
                completion_tokens,
                total_tokens,
            } => {
                println!("\n📍 MODEL: {}", model);
                println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
                println!("{}", text);
                println!();
                println!("📊 Stats:");
                println!("   - Time: {:?}", duration);
                println!("   - Input tokens: {}", prompt_tokens);
                println!("   - Output tokens: {}", completion_tokens);
                println!("   - Total tokens: {}", total_tokens);
            }
            Outcome::Err(e) => {
                println!("\n📍 MODEL: {}", model);
                println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
                eprintln!("❌ Error: {}", e);
            }
        }
    }

    println!("\n========================================");
    println!("  Comparison Complete");
    println!("========================================");

    Ok(())
}
