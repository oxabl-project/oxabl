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
    /// Opens the first connection and then the second.
    ///
    /// # Errors
    ///
    /// The error of the socket, `ConnectionRefused` when no AVM listens.
    pub fn connect(address: SocketAddr, timeout: Duration) -> io::Result<TcpLink> {
        let receive = TcpStream::connect_timeout(&address, timeout)?;
        let send = TcpStream::connect_timeout(&address, timeout)?;
        send.set_nodelay(true)?;
        send.set_write_timeout(Some(timeout))?;
        Ok(TcpLink { receive, send })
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
