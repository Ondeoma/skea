#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードや DB のプライマリを止めながら、タスクの作成・読み出しが続けられるか（流れは lib.sh の ha_check）
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
KEY=HA$(date +%H%M%S | cut -c3-6)
ha_prepare() { PROJECT=$(ha_api POST /api/projects "{\"key\":\"$KEY\",\"name\":\"HA 試験\"}" | ha_json "d['id']"); }
ha_create() { ha_api POST "/api/projects/$PROJECT/tasks" "{\"title\":\"$1\"}" | ha_json "d['key']"; }
ha_read() { ha_api GET "/api/tasks/$1"; }
ha_count() { ha_api GET "/api/search?q=project:$KEY" | ha_json "d['total']"; }
ha_check
