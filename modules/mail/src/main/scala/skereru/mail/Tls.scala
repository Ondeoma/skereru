package skereru.mail

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.KeyStore
import java.security.cert.X509Certificate
import javax.net.ssl.{KeyManagerFactory, SSLContext, SSLSocket, TrustManager, X509TrustManager}
import scala.jdk.CollectionConverters.*

object Tls {

  /** TLS 1.2 以上・前方秘匿性のある AEAD の暗号だけを使う。 */
  def harden(s: SSLSocket): Unit = {
    s.setEnabledProtocols(Array("TLSv1.3", "TLSv1.2").filter(s.getSupportedProtocols.contains))
    val strong = s.getSupportedCipherSuites.filter { c =>
      c.startsWith("TLS_AES_") || c.startsWith("TLS_CHACHA20_") ||
      (c.startsWith("TLS_ECDHE_") && (c.contains("_GCM_") || c.contains("CHACHA20")))
    }
    if strong.nonEmpty then s.setEnabledCipherSuites(strong)
    val p = s.getSSLParameters
    p.setUseCipherSuitesOrder(true)
    preferPostQuantum(p)
    s.setSSLParameters(p)
  }

  /** 量子耐性のある鍵交換（ML-KEM と X25519 のハイブリッド）. JDK が対応していれば先頭に置く（相手が対応していなければ次の方式になる）. */
  val PostQuantumGroup = "X25519MLKEM768"

  def preferPostQuantum(p: javax.net.ssl.SSLParameters): Unit =
    Option(p.getNamedGroups).filter(_.contains(PostQuantumGroup)).foreach(gs =>
      p.setNamedGroups(PostQuantumGroup +: gs.filterNot(_ == PostQuantumGroup))
    )

  /** PEM の証明書（鎖）と秘密鍵から SSLContext を作る（sbirds-lib の ServerTls と同じ読み方）. */
  def fromPem(certPem: String, keyPem: String): SSLContext = sbirds.http.ServerTls.sslContext(certPem, keyPem)

  private def context(ks: KeyStore, pass: Array[Char]): SSLContext = {
    val kmf = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
    kmf.init(ks, pass)
    val ctx = SSLContext.getInstance("TLS")
    ctx.init(kmf.getKeyManagers, null, null)
    ctx
  }

  /** 開発用の自己署名の証明書（JDK の keytool で作る）。 */
  def selfSigned(host: String): SSLContext = {
    val dir = Files.createTempDirectory("skereru-tls")
    val ks = dir.resolve("self.p12")
    val keytool = Path.of(System.getProperty("java.home"), "bin", "keytool").toString
    val pb = new ProcessBuilder(
      keytool,
      "-genkeypair",
      "-alias",
      "tls",
      "-keyalg",
      "EC",
      "-groupname",
      "secp256r1",
      "-dname",
      s"CN=$host",
      "-validity",
      "3650",
      "-keystore",
      ks.toString,
      "-storetype",
      "PKCS12",
      "-storepass",
      "changeit",
      "-keypass",
      "changeit",
      "-ext",
      s"SAN=dns:$host,dns:localhost,ip:127.0.0.1"
    )
    pb.redirectErrorStream(true)
    val p = pb.start()
    val out = new String(p.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    if p.waitFor() != 0 then throw IllegalStateException(s"自己署名の証明書を作れません: $out")
    val store = KeyStore.getInstance("PKCS12")
    val in = Files.newInputStream(ks)
    try store.load(in, "changeit".toCharArray)
    finally in.close()
    Files.deleteIfExists(ks); Files.deleteIfExists(dir)
    context(store, "changeit".toCharArray)
  }

  /** 証明書を確かめない（外への配送で、相手の証明書が自己署名のときに使う。暗号化はする）。 */
  lazy val trustAll: SSLContext = {
    val tm = new X509TrustManager {
      def checkClientTrusted(c: Array[X509Certificate], a: String): Unit = ()
      def checkServerTrusted(c: Array[X509Certificate], a: String): Unit = ()
      def getAcceptedIssuers: Array[X509Certificate] = Array.empty
    }
    val ctx = SSLContext.getInstance("TLS")
    ctx.init(null, Array[TrustManager](tm), null)
    ctx
  }

  /** 証明書の SAN（確認用）。 */
  def names(c: X509Certificate): List[String] =
    Option(c.getSubjectAlternativeNames).toList.flatMap(_.asScala.toList.map(_.get(1).toString))
}
