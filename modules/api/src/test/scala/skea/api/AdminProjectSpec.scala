package skea.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

/** システム管理者にも、メンバーでないプロジェクトは通常の API では見えない. 管理の API でメンバーを変えると見える. DB を使う（ApiDbSuite）。 */
class AdminProjectSpec extends ApiDbSuite {

  private def ids(j: Json) = j.asArray.toList.flatten.flatMap(_.hcursor.get[String]("id").toOption)

  withEnv("管理者とメンバーでないプロジェクト") { env =>
    for {
      (owner, ot) <- env.user("持ち主")
      (boss, bt) <- env.user("管理者")
      _ <- env.users.update(boss.id, Some(true), None)
      pid <- env.projects.create(
        "HR" + owner.id.toString.take(5).toUpperCase.replaceAll("[^A-Z0-9]", "X"),
        "人事",
        "",
        owner.id
      )
        .map(_.toOption.get)
      (_, task) <- env.post(ot, s"/api/projects/$pid/tasks", Json.obj("title" -> "評価の見直し".asJson))
      key = task.hcursor.get[String]("key").toOption.get
      // 通常の API: 一覧・設定・タスク・検索・メンションの候補のどれにも出ない
      (_, list) <- env.get(bt, "/api/projects?archived=true")
      _ = assert(!ids(list).contains(pid.toString))
      sts <- List(s"/api/projects/$pid", s"/api/projects/$pid/meta", s"/api/projects/$pid/members", s"/api/tasks/$key")
        .traverse(env.get(bt, _).map(_._1))
      _ = assertEquals(sts.distinct, List(Status.NotFound))
      aud <- env.projects.audience(pid)
      _ = assertEquals(aud.map(_.id), List(owner.id))
      // 管理の API: 管理者だけ. 名前と人数・メンバーの設定だけを返す
      (no, _) <- env.get(ot, "/api/admin/projects")
      (no2, _) <- env.put(
        ot,
        s"/api/admin/projects/$pid/members",
        Json.obj("userId" -> owner.id.asJson, "role" -> "admin".asJson)
      )
      _ = assertEquals((no, no2), (Status.Forbidden, Status.Forbidden))
      row = (j: Json) => j.asArray.toList.flatten.find(_.hcursor.get[String]("id").contains(pid.toString)).get.hcursor
      (_, all) <- env.get(bt, "/api/admin/projects")
      _ = assertEquals(
        (row(all).get[Boolean]("visible"), row(all).get[Int]("people"), row(all).get[Boolean]("hasAdmin")),
        (Right(false), Right(1), Right(true))
      )
      (ms, mem) <- env.get(bt, s"/api/admin/projects/$pid/members")
      _ = assertEquals((ms, mem.asArray.map(_.size)), (Status.Ok, Some(1)))
      // 自分を加えると見え、その権限どおり（閲覧では編集できない）. 外すとまた見えない
      (add, _) <-
        env.put(bt, s"/api/admin/projects/$pid/members", Json.obj("userId" -> boss.id.asJson, "role" -> "view".asJson))
      (see, _) <- env.get(bt, s"/api/tasks/$key")
      (edit, _) <- env.post(bt, s"/api/projects/$pid/tasks", Json.obj("title" -> "x".asJson))
      _ = assertEquals((add, see, edit), (Status.NoContent, Status.Ok, Status.Forbidden))
      (del, _) <- env.delete(bt, s"/api/admin/projects/$pid/members/${boss.id}")
      (gone, _) <- env.get(bt, s"/api/tasks/$key")
      (still, _) <- env.get(ot, s"/api/tasks/$key")
      _ = assertEquals((del, gone, still), (Status.NoContent, Status.NotFound, Status.Ok))
      // アーカイブも、メンバーにならずにできる
      (ar, _) <- env.call(bt, Method.PATCH, s"/api/admin/projects/$pid", Some(Json.obj("archived" -> true.asJson)))
      p <- env.projects.find(pid)
      _ = assertEquals((ar, p.map(_.archived)), (Status.NoContent, Some(true)))
    } yield ()
  }
}
