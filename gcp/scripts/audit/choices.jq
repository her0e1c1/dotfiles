def service_name:
  {
    run: "Cloud Run",
    compute: "Compute Engine",
    container: "GKE",
    cloudsql: "Cloud SQL",
    storage: "Cloud Storage",
    bigquery: "BigQuery",
    pubsub: "Pub/Sub",
    secretmanager: "Secret Manager",
    iam: "IAM",
    cloudresourcemanager: "Resource Manager"
  }[rtrimstr(".googleapis.com")] as $name
  | if $name then "\($name)  \(.)" else . end;

def key:
  if $step == "resource" then {resource, location}
  else {($step): .[$step]} end;

def title:
  if $step == "service" then .service | service_name
  elif $step == "resource" then
    [(if .resource | contains("/") then .resource | split("/") | last else empty end),
     .location, .resource] | map(select(. != "")) | join("  ")
  else .method end;

def history:
  .value
  | [.time, .actor, (.method | split(".") | last), .result,
     (if $filters.service == null then .service else empty end),
     (if $filters.resource == null then .resource, .location else empty end),
     (.delegatedBy[] | "via \(.)"),
     (if .originalPrincipal != "" then "initiated by \(.originalPrincipal)" else empty end)]
  | map(select(. != "")) | join("  ");

.entries | to_entries | map(select(.value + $filters == .value))
| if $step == "entry" then
    .[] | "\(.key)\t\(history)"
  else
    ({"service":"services", "resource":"resources", "method":"operations"}[$step]) as $plural
    | "\($filters | tojson)\tAll \($plural) (\(length))",
      (group_by(.value | key) | sort_by(.[0].key) | .[]
       | (.[0].value | key) as $key
       | "\($filters + $key | tojson)\t\($key | title) (\(length))")
  end
