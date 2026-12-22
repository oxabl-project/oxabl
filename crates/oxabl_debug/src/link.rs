//! The two sockets of an AVM that runs with `-debugReady <port>`.

use std::io::{self, Read, Write};
use std::net::{Shutdown, SocketAddr, TcpStream};
use std::time::Duration;

/// What the session needs from the transport. A test can stand in a pipe.
pub trait Link {
    /// Writes all the bytes on the command socket.
    ///
    /// # Errors
    ///
    /// The error of the socket.
    fn send(&mut self, bytes: &[u8]) -> io::Result<()>;

    /// Reads what the AVM sent, waiting at most `wait`. `Ok(0)` is the end of the stream. A wait
    /// that ends with no byte is `TimedOut` or `WouldBlock`.
    ///
    /// # Errors
    ///
    /// The error of the socket.
    fn receive(&mut self, buffer: &mut [u8], wait: Duration) -> io::Result<usize>;
}

/// The AVM sends everything on the first connection and runs the commands of the second: a
/// command sent on the first connection is ignored, and with only the first made the program
/// stays held.
#[derive(Debug)]
pub struct TcpLink {
    receive: TcpStream,
    send: TcpStream,
}

impl TcpLink {
    /// Opens the first connection and then the second. A second connection that fails is tried
    /// again while `again` says so, with the first one open: the AVM serves one client for its
    /// life, and a client that closes its first connection has left, so no later pair reaches it.
    ///
    /// # Errors
    ///
    /// The error of the socket: of the first connection, `ConnectionRefused` when no AVM
    /// listens, or of the last try of the second.
    pub fn connect(
        address: SocketAddr,
        timeout: Duration,
        again: impl FnMut() -> bool,
    ) -> io::Result<TcpLink> {
        let (receive, send) = open_pair(|| TcpStream::connect_timeout(&address, timeout), again)?;
        send.set_nodelay(true)?;
        send.set_write_timeout(Some(timeout))?;
        Ok(TcpLink { receive, send })
    }
}

fn open_pair<S>(
    mut open: impl FnMut() -> io::Result<S>,
    mut again: impl FnMut() -> bool,
) -> io::Result<(S, S)> {
    let first = open()?;
    loop {
        match open() {
            Ok(second) => return Ok((first, second)),
            Err(error) if !again() => return Err(error),
            Err(_) => {}
        }
    }
}

impl Link for TcpLink {
    fn send(&mut self, bytes: &[u8]) -> io::Result<()> {
        self.send.write_all(bytes)?;
        self.send.flush()
    }

    fn receive(&mut self, buffer: &mut [u8], wait: Duration) -> io::Result<usize> {
        // A zero timeout is an error of the socket: wait at least a millisecond.
        self.receive
            .set_read_timeout(Some(wait.max(Duration::from_millis(1))))?;
        self.receive.read(buffer)
    }
}

// The AVM runs the program to its end when the client shuts the connections down, and can stay
// stopped when the client only drops them while a thread still reads.
impl Drop for TcpLink {
    fn drop(&mut self) {
        if self.send.shutdown(Shutdown::Both).is_err() {
            // Already closed by the peer.
        }
        if self.receive.shutdown(Shutdown::Both).is_err() {
            // Already closed by the peer.
        }
    }
}

#[cfg(test)]
mod tests {
    use std::net::TcpListener;

    use super::*;

    #[test]
    fn a_refused_second_connection_is_tried_again_with_the_first_one_open() {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let address = listener.local_addr().unwrap();
        let mut tries = 0;
        let (mut first, _second) = open_pair(
            || {
                tries += 1;
                match tries {
                    2 => Err(io::Error::from(io::ErrorKind::ConnectionRefused)),
                    _ => TcpStream::connect(address),
                }
            },
            || true,
        )
        .unwrap();

        let (mut accepted, _) = listener.accept().unwrap();
        let _second_accepted = listener.accept().unwrap();
        listener.set_nonblocking(true).unwrap();
        assert_eq!(
            listener.accept().unwrap_err().kind(),
            io::ErrorKind::WouldBlock,
            "the listener saw a third connection"
        );
        // The first connection that the listener took is still the one the client reads.
        accepted.write_all(b"x").unwrap();
        let mut byte = [0_u8; 1];
        first.read_exact(&mut byte).unwrap();
        assert_eq!(&byte, b"x");
    }

    #[test]
    fn a_second_connection_that_is_not_tried_again_gives_its_error() {
        let mut tries = 0;
        let error = open_pair(
            || {
                tries += 1;
                match tries {
                    1 => Ok(()),
                    _ => Err(io::Error::from(io::ErrorKind::TimedOut)),
                }
            },
            || false,
        )
        .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::TimedOut);
        assert_eq!(tries, 2);
    }
}
