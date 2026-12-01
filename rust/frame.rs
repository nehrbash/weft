use std::{io, time::Duration};
use tokio::io::{AsyncBufRead, AsyncBufReadExt, AsyncWrite, AsyncWriteExt};
use tokio::time::timeout;

/// One ACP line can carry a whole tool result or base64 image; exceeding this kills the provider.
pub const PROVIDER_FRAME: usize = 16 * 1024 * 1024;
/// Socket frames wrap one ACP message in a broker envelope; keep in sync with acp.scm message-limit.
pub const MAX_FRAME: usize = PROVIDER_FRAME + 1024 * 1024;
pub const IPC_LIMIT: usize = MAX_FRAME * 2;

pub fn invalid(message: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

pub async fn read_raw<R: AsyncBufRead + Unpin>(
    reader: &mut R,
    idle: Option<Duration>,
    assembly: Duration,
    limit: usize,
) -> io::Result<Option<Vec<u8>>> {
    let first = async { reader.fill_buf().await.map(|bytes| bytes.is_empty()) };
    let empty = match idle {
        Some(duration) => timeout(duration, first).await??,
        None => first.await?,
    };
    if empty {
        return Ok(None);
    }
    timeout(assembly, async {
        let mut result = Vec::new();
        loop {
            let bytes = reader.fill_buf().await?;
            if bytes.is_empty() {
                return Err(invalid("Transport ended inside a frame"));
            }
            let end = bytes.iter().position(|byte| *byte == b'\n');
            let count = end.map_or(bytes.len(), |end| end + 1);
            if result.len() + count > limit {
                return Err(invalid("Transport frame exceeds limit"));
            }
            result.extend_from_slice(&bytes[..count]);
            reader.consume(count);
            if end.is_some() {
                result.pop();
                std::str::from_utf8(&result).map_err(|_| invalid("Invalid UTF-8 frame"))?;
                return Ok(Some(result));
            }
        }
    })
    .await?
}

pub async fn read_json<R: AsyncBufRead + Unpin>(
    reader: &mut R,
    idle: Option<Duration>,
    assembly: Duration,
    limit: usize,
) -> io::Result<Option<serde_json::Value>> {
    read_raw(reader, idle, assembly, limit)
        .await?
        .map(|bytes| serde_json::from_slice(&bytes).map_err(io::Error::from))
        .transpose()
}

pub async fn write_raw<W: AsyncWrite + Unpin>(
    writer: &mut W,
    bytes: &[u8],
    deadline: Duration,
    limit: usize,
) -> io::Result<()> {
    if bytes.len() >= limit || bytes.contains(&b'\n') {
        return Err(invalid("Invalid or oversized transport frame"));
    }
    timeout(deadline, async {
        writer.write_all(bytes).await?;
        writer.write_all(b"\n").await?;
        writer.flush().await
    })
    .await?
}

pub async fn write_json<W: AsyncWrite + Unpin>(
    writer: &mut W,
    value: &serde_json::Value,
    deadline: Duration,
    limit: usize,
) -> io::Result<()> {
    write_raw(writer, &serde_json::to_vec(value)?, deadline, limit).await
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::{BufReader, duplex};

    #[tokio::test]
    async fn split_utf8_and_multiple_frames() {
        let (mut writer, reader) = duplex(64);
        tokio::spawn(async move {
            writer.write_all(&[b'"', 0xc3]).await.unwrap();
            tokio::task::yield_now().await;
            writer
                .write_all(&[0xa9, b'"', b'\n', b'{', b'}', b'\n'])
                .await
                .unwrap();
        });
        let mut reader = BufReader::new(reader);
        assert_eq!(
            read_json(&mut reader, None, Duration::from_secs(1), 64)
                .await
                .unwrap(),
            Some("é".into())
        );
        assert_eq!(
            read_json(&mut reader, None, Duration::from_secs(1), 64)
                .await
                .unwrap(),
            Some(serde_json::json!({}))
        );
    }

    #[tokio::test]
    async fn partial_frame_times_out_and_bytes_are_bounded() {
        let (mut writer, reader) = duplex(64);
        writer.write_all(b"partial").await.unwrap();
        let mut reader = BufReader::new(reader);
        assert!(
            read_raw(&mut reader, None, Duration::from_millis(20), 64)
                .await
                .is_err()
        );
        let mut reader = BufReader::new("éé\n".as_bytes());
        assert!(
            read_raw(&mut reader, None, Duration::from_secs(1), 4)
                .await
                .is_err()
        );
    }

    #[tokio::test]
    async fn blocked_writer_has_deadline() {
        let (mut writer, _reader) = duplex(1);
        assert!(
            write_raw(&mut writer, b"blocked", Duration::from_millis(20), 64)
                .await
                .is_err()
        );
    }
}
