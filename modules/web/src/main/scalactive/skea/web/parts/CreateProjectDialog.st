<script lang="scala">
import skea.web.*
import io.circe.syntax.*
import skea.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// プロジェクトの作成ダイアログ（ホームと管理画面から開く）. 作ったら onCreated に渡す.
case class Props(onClose: Unit => Unit, onCreated: ProjectDto => Unit)

case class State(key: RV[String] = RV(""), name: RV[String] = RV(""), error: RV[String] = RV(""), busy: RV[Boolean] = RV(false))

def initState(props: Props) = State()

def create(s: State, props: Props): Unit = if (!s.busy.v) {
  s.error := ""
  s.busy := true
  Api.post[ProjectDto]("/api/projects", CreateProjectReq(s.key.v.trim.toUpperCase, s.name.v.trim, None).asJson).onComplete {
    case Success(p) =>
      s.busy := false
      Store.loadProjects()
      props.onCreated(p)
      props.onClose(())
    case Failure(e) =>
      s.busy := false
      s.error := e.getMessage
  }
}
</script>

<template>
  <Modal :onClose="_ => props.onClose(())">
    <form @submit.prevent="create(s, props)">
      <h2>プロジェクトを作成</h2>
      <label class="field"><span>キー（英大文字で始まる2〜10文字。タスクIDの頭になります）</span><input type="text" v-model="s.key" placeholder="SKEA"></label>
      <label class="field"><span>名前</span><input type="text" v-model="s.name"></label>
      <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
      <div class="actions save-actions"><button type="button" @click="props.onClose(())">キャンセル</button><button type="submit" class="primary" :disabled="s.busy">作成</button></div>
    </form>
  </Modal>
</template>
