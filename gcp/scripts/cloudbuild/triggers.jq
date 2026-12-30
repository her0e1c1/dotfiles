def repository($event):
  ($event.repository // $event.gitRepositoryLink // $event.name // $event.repoSlug //
   .triggerTemplate.repoName // .sourceToBuild.repository // .sourceToBuild.uri // "-")
  | split("/") | last;

def revision($event):
  ($event.push // $event.pullRequest // .triggerTemplate // {}) as $filter
  | ($filter.branch // $filter.tag // $filter.branchName // $filter.tagName // .sourceToBuild.ref // "-") as $ref
  | if $filter.invertRegex then "except " + $ref else $ref end;

.[]
| select($mode != "run" or .disabled != true)
| (.repositoryEventConfig // .github // .developerConnectEventConfig // .bitbucketServerTriggerConfig // {}) as $event
| [.name // .id, repository($event), revision($event), (if .disabled then "DISABLED" else "ENABLED" end)]
| map(gsub("[[:cntrl:]]"; " "))
| join("\t")
