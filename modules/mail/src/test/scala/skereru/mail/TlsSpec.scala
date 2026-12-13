package skereru.mail

class TlsSpec extends munit.FunSuite {
  test("TLS の鍵交換は、量子耐性のある X25519MLKEM768 を先頭にする（ほかの方式も残す）") {
    val p = javax.net.ssl.SSLContext.getDefault.getDefaultSSLParameters
    val before = p.getNamedGroups.toList
    Tls.preferPostQuantum(p)
    assertEquals(p.getNamedGroups.headOption, Some(Tls.PostQuantumGroup))
    assertEquals(p.getNamedGroups.toSet, before.toSet)
  }
}
