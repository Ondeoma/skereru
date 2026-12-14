package skereru.auth

import sbirds.auth.{Identity, OidcConfig}

/**
 * OIDC のログインの設定. ログインそのものは sbirds-lib の OidcClient（署名の確認・JWKS と discovery の取り直し付き）を使う.
 * trustEmail: email_verified がない IdP（Microsoft Entra ID など）でも、メールアドレスを確かめ済みとして扱う（OIDC_TRUST_EMAIL）.
 */
final case class OidcSettings(config: OidcConfig, trustEmail: Boolean = false)

object Oidc {

  /**
   * アカウントの結び付け・メールボックスの自動作成に使ってよいメールアドレス（IdP が確かめたものだけ）.
   * ID トークンに email_verified があればそれに従い、なければ trustEmail に従う.
   */
  def verifiedEmail(id: Identity, trustEmail: Boolean): Option[String] =
    id.email.filter(_ => id.emailVerified.getOrElse(trustEmail))
}
