use crate::frame;
use serde_json::{Value, json};
use std::{io, time::Duration};
use tokio::io::BufReader;

fn error(error: impl std::fmt::Display) -> io::Error {
    io::Error::other(error.to_string())
}

fn parameter(value: &Value) -> io::Result<turso::Value> {
    match value {
        Value::Null => Ok(turso::Value::Null),
        Value::Bool(value) => Ok(turso::Value::Integer(i64::from(*value))),
        Value::String(value) => Ok(turso::Value::Text(value.clone())),
        Value::Number(value) if value.is_i64() => {
            Ok(turso::Value::Integer(value.as_i64().unwrap()))
        }
        Value::Number(value) => value
            .as_f64()
            .map(turso::Value::Real)
            .ok_or_else(|| error("Invalid SQL number")),
        _ => Err(error("Expected scalar SQL parameter")),
    }
}

async fn statements(connection: &turso::Connection, request: &Value) -> io::Result<Value> {
    let statements = request["statements"]
        .as_array()
        .ok_or_else(|| error("Expected SQL statements"))?;
    if statements.len() > 4096 {
        return Err(error("Too many SQL statements"));
    }
    let mut results = Vec::new();
    for statement in statements {
        let sql = statement["sql"]
            .as_str()
            .ok_or_else(|| error("Expected SQL text"))?;
        let params = statement["params"]
            .as_array()
            .ok_or_else(|| error("Expected SQL parameters"))?
            .iter()
            .map(parameter)
            .collect::<io::Result<Vec<_>>>()?;
        if statement["query"] == true {
            let mut rows = connection.query(sql, params).await.map_err(error)?;
            let mut result = Vec::new();
            while let Some(row) = rows.next().await.map_err(error)? {
                let mut columns = Vec::new();
                for i in 0..row.column_count() {
                    columns.push(match row.get_value(i).map_err(error)? {
                        turso::Value::Null => Value::Null,
                        turso::Value::Integer(value) => json!(value),
                        turso::Value::Real(value) => json!(value),
                        turso::Value::Text(value) => json!(value),
                        turso::Value::Blob(_) => {
                            return Err(error("Binary SQL results are unsupported"));
                        }
                    });
                }
                result.push(Value::Array(columns));
                if result.len() > 100000 {
                    return Err(error("SQL result exceeds row limit"));
                }
            }
            if let Some(expected) = statement["expect"].as_u64() {
                if result.len() as u64 != expected {
                    return Err(error("SQL precondition failed"));
                }
            }
            results.push(Value::Array(result));
        } else {
            let changed = connection.execute(sql, params).await.map_err(error)?;
            if let Some(expected) = statement["expect"].as_u64() {
                if changed != expected {
                    return Err(error("SQL precondition failed"));
                }
            }
            results.push(json!(changed));
        }
    }
    Ok(Value::Array(results))
}

async fn request(connection: &turso::Connection, input: &Value) -> io::Result<Value> {
    let transactional = input["transaction"] == true;
    if transactional {
        connection
            .execute("BEGIN IMMEDIATE", ())
            .await
            .map_err(error)?;
    }
    let result = statements(connection, input).await;
    match result {
        Ok(value) => {
            if transactional {
                if let Err(failure) = connection.execute("COMMIT", ()).await {
                    let _ = connection.execute("ROLLBACK", ()).await;
                    return Err(error(failure));
                }
            }
            Ok(value)
        }
        Err(failure) => {
            if transactional {
                connection.execute("ROLLBACK", ()).await.map_err(error)?;
            }
            Err(failure)
        }
    }
}

pub async fn run(path: &str) -> io::Result<()> {
    // Database sidecars contain the same private data as the main database.
    unsafe {
        libc::umask(0o077);
    }
    let database = turso::Builder::new_local(path)
        .build()
        .await
        .map_err(error)?;
    let connection = database.connect().map_err(error)?;
    connection
        .execute("PRAGMA foreign_keys = ON", ())
        .await
        .map_err(error)?;
    connection
        .execute("PRAGMA synchronous = FULL", ())
        .await
        .map_err(error)?;
    connection
        .busy_timeout(Duration::from_secs(5))
        .map_err(error)?;
    let mut input = BufReader::new(tokio::io::stdin());
    let mut output = tokio::io::stdout();
    frame::write_json(
        &mut output,
        &json!({"ready": true}),
        Duration::from_secs(10),
        frame::IPC_LIMIT,
    )
    .await?;
    while let Some(input) =
        frame::read_json(&mut input, None, Duration::from_secs(15), frame::IPC_LIMIT).await?
    {
        if input["close"] == true {
            let mut checkpoint = connection
                .query("PRAGMA wal_checkpoint(TRUNCATE)", ())
                .await
                .map_err(error)?;
            while checkpoint.next().await.map_err(error)?.is_some() {}
            frame::write_json(
                &mut output,
                &json!({"closed": true}),
                Duration::from_secs(10),
                frame::IPC_LIMIT,
            )
            .await?;
            return Ok(());
        }
        let reply = match request(&connection, &input).await {
            Ok(value) => json!({"ok": true, "result": value}),
            Err(failure) => json!({"ok": false, "error": failure.to_string()}),
        };
        frame::write_json(
            &mut output,
            &reply,
            Duration::from_secs(15),
            frame::IPC_LIMIT,
        )
        .await?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn ownership_and_rollback() {
        let database = turso::Builder::new_local(":memory:").build().await.unwrap();
        let connection = database.connect().unwrap();
        connection.execute_batch("PRAGMA foreign_keys=ON; CREATE TABLE sessions(id TEXT PRIMARY KEY); CREATE TABLE claims(path TEXT PRIMARY KEY, owner TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE);").await.unwrap();
        assert!(
            connection
                .execute("INSERT INTO claims VALUES('/a', 'missing')", ())
                .await
                .is_err()
        );
        let batch = json!({"transaction": true, "statements": [
            {"sql": "INSERT INTO sessions VALUES(?)", "params": ["owner"]},
            {"sql": "INSERT INTO claims VALUES(?, ?)", "params": ["/a", "missing"]}
        ]});
        assert!(request(&connection, &batch).await.is_err());
        let mut rows = connection
            .query("SELECT count(*) FROM sessions", ())
            .await
            .unwrap();
        assert_eq!(
            rows.next().await.unwrap().unwrap().get::<i64>(0).unwrap(),
            0
        );
        connection
            .execute("INSERT INTO sessions VALUES(?)", ["owner"])
            .await
            .unwrap();
        connection
            .execute("INSERT INTO claims VALUES(?, ?)", ["/a", "owner"])
            .await
            .unwrap();
        connection
            .execute("DELETE FROM sessions", ())
            .await
            .unwrap();
        let mut rows = connection
            .query("SELECT count(*) FROM claims", ())
            .await
            .unwrap();
        assert_eq!(
            rows.next().await.unwrap().unwrap().get::<i64>(0).unwrap(),
            0
        );
    }

    #[tokio::test]
    async fn competing_writers_cannot_both_acquire() {
        let database = turso::Builder::new_local(":memory:").build().await.unwrap();
        let first = database.connect().unwrap();
        let second = database.connect().unwrap();
        second.busy_timeout(Duration::from_millis(10)).unwrap();
        first
            .execute("CREATE TABLE claims(path TEXT PRIMARY KEY)", ())
            .await
            .unwrap();
        first.execute("BEGIN IMMEDIATE", ()).await.unwrap();
        first
            .execute("INSERT INTO claims VALUES('/work')", ())
            .await
            .unwrap();
        let acquisition = json!({"transaction": true, "statements": [
            {"sql": "SELECT path FROM claims WHERE path='/work'", "params": [], "query": true, "expect": 0},
            {"sql": "INSERT INTO claims VALUES('/work')", "params": []}
        ]});
        assert!(request(&second, &acquisition).await.is_err());
        first.execute("COMMIT", ()).await.unwrap();
        assert!(request(&second, &acquisition).await.is_err());
        assert!(second.is_autocommit().unwrap());
    }
}
