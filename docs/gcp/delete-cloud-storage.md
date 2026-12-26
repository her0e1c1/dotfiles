# Delete Cloud Storage objects or buckets

`mise run sync` installs `google_cloud_platform_delete` alongside `gcp`. It has its own
[deletion tasks](../../gcp/delete/mise.toml). These commands **preview** what `gcloud storage` would delete.

```bash
google_cloud_platform_delete gcs-object --target dev gs://example-bucket/tmp/report.csv
google_cloud_platform_delete gcs-prefix --target dev gs://example-bucket/tmp/
google_cloud_platform_delete gcs-bucket --target dev gs://example-bucket
```

- `gcs-object` selects one exact name. It cannot end in `/`.
- `gcs-prefix` selects every live object whose name starts with a nonempty prefix
  ending in `/`. For example, `tmp/` includes `tmp/a/b` and the marker object `tmp/`
  if present. It excludes `tmp-old/b`.
- `gcs-bucket` selects **all live and older versions, then the bucket itself**.
  Use `gs://bucket` or `gs://bucket/` without a path. An empty bucket still requires
  confirmation. [Soft delete](https://docs.cloud.google.com/storage/docs/soft-delete)
  retention still applies.

Use literal names, without wildcards or `#`.

Pass `--target` every time. The command ignores `GCP_TARGET`. You can preview any target.
Only targets named `dev`, `stg` or `staging` accept `--execute`. A local name can point to
any project, so check the project ID and account in the preview.

Unset `CLOUDSDK_CORE_PROJECT` and `CLOUDSDK_ACTIVE_CONFIG_NAME` first. The command checks
that the bucket belongs to the target project.

To delete, add `--execute` in a terminal. Review the list, then type the project ID
and the full `gs://` URI exactly as supplied. `gcs-object` and `gcs-prefix` leave the bucket
and older versions alone.

**`gcloud storage rm` selects again when it runs, so it also deletes objects added after the
preview. A failure does not restore what was already deleted.**

Preview requires access to `gcloud projects describe`, `storage.buckets.get` and
either `storage.objects.get` for one object or `storage.objects.list` for a prefix or bucket.
Deleting objects requires `storage.objects.delete`. Deleting the bucket also requires
`storage.buckets.delete`.
