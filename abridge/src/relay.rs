//! A STUN and TURN server inside abridge, for the video at a table.  Browsers
//! send video straight to each other when they can.  STUN tells a browser the
//! address that others see it at, and TURN forwards the packets between two
//! browsers that can't reach each other.  The video is encrypted from one
//! browser to the other, so the relay can't watch it.

use async_trait::async_trait;
use std::any::Any;
use std::net::{IpAddr, Ipv4Addr, SocketAddr};
use std::ops::RangeInclusive;
use std::sync::Arc;
use std::time::Duration;
use tokio::net::UdpSocket;
use turn::auth::{generate_long_term_credentials, LongTermAuthHandler};
use turn::relay::relay_range::RelayAddressGeneratorRanges;
use turn::relay::RelayAddressGenerator;
use turn::server::config::{ConnConfig, ServerConfig};
use turn::server::Server;
use util::vnet::net::Net;
use util::Conn;

/// The port that STUN and TURN are served on.
pub(crate) const PORT: u16 = 3478;
/// The ports that relayed packets go through, one for each connection being
/// relayed.  The firewall has to let UDP in on these and on [`PORT`].
const RELAY_PORTS: RangeInclusive<u16> = 49152..=50151;
/// How long a player has to start using a password.  A relayed connection
/// that has started can go on for longer.
const PASSWORD_LIFETIME: Duration = Duration::from_hours(6);

/// A running STUN and TURN server.
pub(crate) struct Relay {
    /// The server stops when this is dropped.
    _server: Server,
    /// What passwords are made from.  It is new each time abridge starts.
    secret: String,
    /// Where browsers reach the server.
    url_host: String,
    port: u16,
}

/// What a relay needs to know to start.
pub(crate) struct RelayConfig {
    /// The address to listen on.
    pub(crate) bind: IpAddr,
    /// The address that the outside world sends to.
    pub(crate) public_ip: Ipv4Addr,
    /// The name that browsers are given for the server.
    pub(crate) url_host: String,
    /// The port for STUN and TURN, or 0 for any free one.
    pub(crate) port: u16,
    /// Whether packets may be relayed to private and loopback addresses,
    /// which only a server being tried out on one machine or network wants.
    pub(crate) allow_private: bool,
}

impl Relay {
    pub(crate) async fn start(config: RelayConfig) -> Result<Self, Box<dyn std::error::Error>> {
        let socket = UdpSocket::bind((config.bind, config.port)).await?;
        let port = socket.local_addr()?.port();
        let secret = format!("{:032x}", rand::random::<u128>());
        let generator = Guarded {
            inner: RelayAddressGeneratorRanges {
                relay_address: IpAddr::V4(config.public_ip),
                min_port: *RELAY_PORTS.start(),
                max_port: *RELAY_PORTS.end(),
                max_retries: 20,
                address: config.bind.to_string(),
                net: Arc::new(Net::new(None)),
            },
            rule: Rule {
                own: config.public_ip,
                allow_private: config.allow_private,
            },
        };
        let server = Server::new(ServerConfig {
            conn_configs: vec![ConnConfig {
                conn: Arc::new(socket),
                relay_addr_generator: Box::new(generator),
            }],
            realm: "abridge".to_string(),
            auth_handler: Arc::new(LongTermAuthHandler::new(secret.clone())),
            channel_bind_timeout: Duration::ZERO,
            alloc_close_notify: None,
        })
        .await?;
        Ok(Relay {
            _server: server,
            secret,
            url_host: config.url_host,
            port,
        })
    }

    /// The servers a browser is told to use, as `RTCPeerConnection` takes
    /// them, with a password that works for a while.
    pub(crate) fn ice_servers(&self) -> serde_json::Value {
        let (username, credential) =
            generate_long_term_credentials(&self.secret, PASSWORD_LIFETIME)
                .expect("the clock is after 1970");
        let at = format!("{}:{}", self.url_host, self.port);
        serde_json::json!([
            { "urls": format!("stun:{at}") },
            {
                "urls": format!("turn:{at}?transport=udp"),
                "username": username,
                "credential": credential,
            },
        ])
    }
}

/// Whether `ip` is an address on the internet at large, rather than one that
/// means this machine, its network, or nothing.
pub(crate) fn is_public(ip: Ipv4Addr) -> bool {
    let [a, b, c, _] = ip.octets();
    !(ip.is_private()
        || ip.is_loopback()
        || ip.is_link_local()
        || ip.is_broadcast()
        || ip.is_multicast()
        || ip.is_documentation()
        // "This network".
        || a == 0
        // Shared by the customers of a provider's NAT.
        || (a == 100 && (64..128).contains(&b))
        // Set aside for protocols and for benchmarking.
        || (a == 192 && b == 0 && c == 0)
        || (a == 198 && (18..20).contains(&b))
        // Reserved.
        || a >= 240)
}

/// Where packets may be relayed to.  Anyone can sit at a table and so get a
/// password, and the TURN library will send wherever it is asked, including to
/// services that only this machine or its network can reach.
#[derive(Clone, Copy)]
struct Rule {
    own: Ipv4Addr,
    allow_private: bool,
}

impl Rule {
    fn allows(self, to: SocketAddr) -> bool {
        let IpAddr::V4(ip) = to.ip() else {
            return false;
        };
        if ip == self.own {
            // Two relayed players reach each other through two of our relay
            // ports, but nothing else on this machine is anyone's peer.
            return RELAY_PORTS.contains(&to.port()) || self.allow_private;
        }
        self.allow_private || is_public(ip)
    }
}

/// Relay addresses whose sockets send only where [`Rule`] allows.
struct Guarded {
    inner: RelayAddressGeneratorRanges,
    rule: Rule,
}

#[async_trait]
impl RelayAddressGenerator for Guarded {
    fn validate(&self) -> Result<(), turn::Error> {
        self.inner.validate()
    }

    fn supports_family(&self, use_ipv4: bool) -> bool {
        self.inner.supports_family(use_ipv4)
    }

    async fn allocate_conn(
        &self,
        use_ipv4: bool,
        requested_port: u16,
    ) -> Result<(Arc<dyn Conn + Send + Sync>, SocketAddr), turn::Error> {
        let (conn, address) = self.inner.allocate_conn(use_ipv4, requested_port).await?;
        let guarded = GuardedConn {
            inner: conn,
            rule: self.rule,
        };
        Ok((Arc::new(guarded), address))
    }
}

/// A relay socket that drops what [`Rule`] does not allow.
struct GuardedConn {
    inner: Arc<dyn Conn + Send + Sync>,
    rule: Rule,
}

#[async_trait]
impl Conn for GuardedConn {
    async fn connect(&self, _addr: SocketAddr) -> Result<(), util::Error> {
        // A connected socket's `send` would go unchecked.  The server never
        // connects one.
        Err(util::Error::ErrUseClosedNetworkConn)
    }

    async fn recv(&self, buf: &mut [u8]) -> Result<usize, util::Error> {
        self.inner.recv(buf).await
    }

    async fn recv_from(&self, buf: &mut [u8]) -> Result<(usize, SocketAddr), util::Error> {
        self.inner.recv_from(buf).await
    }

    async fn send(&self, _buf: &[u8]) -> Result<usize, util::Error> {
        Err(util::Error::ErrUseClosedNetworkConn)
    }

    async fn send_to(&self, buf: &[u8], target: SocketAddr) -> Result<usize, util::Error> {
        if self.rule.allows(target) {
            self.inner.send_to(buf, target).await
        } else {
            // As though it were lost on the way.
            Ok(buf.len())
        }
    }

    fn local_addr(&self) -> Result<SocketAddr, util::Error> {
        self.inner.local_addr()
    }

    fn remote_addr(&self) -> Option<SocketAddr> {
        self.inner.remote_addr()
    }

    async fn close(&self) -> Result<(), util::Error> {
        self.inner.close().await
    }

    fn as_any(&self) -> &(dyn Any + Send + Sync) {
        self
    }
}

#[cfg(test)]
mod tests;
