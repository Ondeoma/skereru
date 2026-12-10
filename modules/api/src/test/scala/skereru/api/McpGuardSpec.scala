package skereru.api

import org.http4s.{Method, Uri}

/** MCP の call_api で、更新を許す入口の判定。 */
class McpGuardSpec extends munit.FunSuite {

  private def ok(m: Method, p: String) = McpGuard.allowed(m, Uri.unsafeFromString(p).path)

  test("GET はすべて許し、更新は許可の一覧にあるものだけ") {
    assert(ok(Method.GET, "/api/me/settings"))
    assert(ok(Method.GET, "/api/filters"))
    assert(ok(Method.POST, "/api/send"))
    assert(ok(Method.POST, "/api/messages/update"))
    assert(ok(Method.PATCH, "/api/mailboxes/0b8c3d4e-0000-0000-0000-000000000001"))
    assert(ok(Method.POST, "/api/scheduled/0b8c3d4e-0000-0000-0000-000000000001/cancel"))
    assert(!ok(Method.PUT, "/api/me/settings"))
    assert(!ok(Method.POST, "/api/filters"))
    assert(!ok(Method.POST, "/api/me/notify-targets"))
    assert(!ok(Method.POST, "/api/admin/users"))
    assert(!ok(Method.POST, "/api/me/api-keys"))
    assert(!ok(Method.POST, "/api/imports/imap"))
    assert(!ok(Method.PUT, "/api/send"))
    assert(!ok(Method.POST, "/api/send/extra"))
  }

  test("パーセントエンコードしたパスでも、復号して比べる") {
    assert(!ok(Method.PUT, "/api/%6De/settings"))
    assert(!ok(Method.POST, "/api/%66ilters"))
    assert(!ok(Method.POST, "/api/%6De/notify-targets"))
    assert(!ok(Method.POST, "/api/%61dmin/users"))
    assert(!ok(Method.POST, "/api/mailboxes%2Fx/empty"))
    // 許可の一覧にあるものは、エンコードしても同じに扱う
    assert(ok(Method.POST, "/%61pi/%73end"))
  }
}
