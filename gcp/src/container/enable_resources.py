#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import os

from common import required

os.execlp(
    "gcloud",
    "gcloud",
    "services",
    "enable",
    "cloudasset.googleapis.com",
    f"--project={required('CLOUDSDK_CORE_PROJECT')}",
)
