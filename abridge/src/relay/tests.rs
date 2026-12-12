use super::*;
use turn::client::{Client, ClientConfig};

#[test]
fn only_public_addresses_are_relayed_to() {
    let own = Ipv4Addr::new(93, 184, 216, 34);
    let rule = Rule {
        own,
        allow_private: false,
    };
    let allows = |ip: &str, port| rule.allows(SocketAddr::new(ip.parse().unwrap(), port));
    assert!(allows("8.8.8.8", 53));
    for ip in [
        "127.0.0.1",
        "127.0.1.1",
        "0.0.0.0",
        "10.1.2.3",
        "172.16.0.1",
        "192.168.1.1",
        "169.254.169.254",
        "100.64.0.1",
        "224.0.0.1",
        "255.255.255.255",
        "::1",
        "::ffff:127.0.0.1",
    ] {
        assert!(!allows(ip, 22), "{ip} is allowed");
    }
    // Another relayed player is at our own address, on a relay port.
    assert!(allows("93.184.216.34", 49152));
    assert!(!allows("93.184.216.34", 22));
}

/// Whether a packet that a client asks the relay to send to a socket on this
/// machine arrives there, using the servers and password a browser is given.
async fn relayed(allow_private: bool) -> bool {
    let relay = Relay::start(RelayConfig {
        bind: Ipv4Addr::LOCALHOST.into(),
        public_ip: Ipv4Addr::LOCALHOST,
        url_host: "127.0.0.1".to_string(),
        port: 0,
        allow_private,
    })
    .await
    .unwrap();
    // The relay's own address is loopback here, so a peer at another loopback
    // address stands for something private.
    let peer = UdpSocket::bind("127.0.0.2:0").await.unwrap();

    let servers = relay.ice_servers();
    let turn = &servers[1];
    let address = format!("127.0.0.1:{}", relay.port);
    let client = Client::new(ClientConfig {
        stun_serv_addr: address.clone(),
        turn_serv_addr: address,
        username: turn["username"].as_str().unwrap().to_string(),
        password: turn["credential"].as_str().unwrap().to_string(),
        realm: "abridge".to_string(),
        software: String::new(),
        rto_in_ms: 0,
        conn: Arc::new(UdpSocket::bind("127.0.0.1:0").await.unwrap()),
        vnet: None,
    })
    .await
    .unwrap();
    client.listen().await.unwrap();
    // Allocating shows that the password works.
    let relay_conn = client.allocate().await.unwrap();
    relay_conn
        .send_to(b"hello", peer.local_addr().unwrap())
        .await
        .unwrap();
    let mut buf = [0; 16];
    let arrived = tokio::time::timeout(Duration::from_millis(500), peer.recv_from(&mut buf)).await;
    client.close().await.unwrap();
    arrived.is_ok()
}

#[tokio::test]
async fn the_relay_forwards_packets() {
    assert!(relayed(true).await);
}

#[tokio::test]
async fn the_relay_does_not_send_to_private_addresses() {
    assert!(!relayed(false).await);
}
