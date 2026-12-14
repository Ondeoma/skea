<script lang="scala">
// 自動化のルールの書き方の説明（条件・差し込みの値・アクション）. カードの編集と JSON の編集の両方で使う
</script>

<template>
  <div class="panel small help">
    <p><b>条件</b>: <code>{"field": "パス", "op": "比較", "value": "値"}</code>、<code>{"all": [...]}</code>、<code>{"any": [...]}</code>、<code>{"not": {...}}</code>。
      比較は eq / neq / contains / not_contains / in / not_in / empty / not_empty / gt / gte / lt / lte / matches（正規表現）/ changed。</p>
    <p><b>差し込みの値</b>: <code>&#123;&#123;task.key&#125;&#125;</code> <code>&#123;&#123;task.title&#125;&#125;</code> <code>&#123;&#123;task.status.name&#125;&#125;</code>
      <code>&#123;&#123;task.assignee.name&#125;&#125;</code> <code>&#123;&#123;task.labels&#125;&#125;</code> <code>&#123;&#123;task.fields.名前&#125;&#125;</code>
      <code>&#123;&#123;task.url&#125;&#125;</code> <code>&#123;&#123;actor.name&#125;&#125;</code> <code>&#123;&#123;today+7&#125;&#125;</code>（日。<code>today+1m</code> は 1 か月後、w は週、y は年）
      <code>&#123;&#123;webhookData.xxx&#125;&#125;</code> <code>&#123;&#123;res.body.xxx&#125;&#125;</code>（Web リクエストの結果）。
      <code>&#123;&#123;値 | default:なし&#125;&#125;</code> のように既定値、<code>&#123;&#123;today+1 | date:yyyy-MM&#125;&#125;</code> のように日付の書式も書けます。</p>
    <p><b>アクション</b>: set_field（field, value）/ transition（status）/ assign（user: reporter・actor・名前・メール・空で解除）/ add_label・remove_label（label）/
      add_watcher（user）/ comment（text、Markdown）/ create_subtask（title, assignee, description）/ create_task（title, projectKey, assignee, status, sprint: active・backlog・名前, taskType, priority, description, markup: jira で説明を Jira の記法として読む）/
      set_sprint（sprint: active・backlog・名前）/ send_email（to, subject, body）/ notify（users: assignee,reporter,watchers / message）/
      web_request（method, url, headers, body, saveAs）/ set_var（name, value）/ if（condition, then, else）/ for_each（target: subtasks・parent・linked, actions）/
      log（message）</p>
  </div>
</template>

<style scoped>
.help code { font-size: .78rem; }
</style>
