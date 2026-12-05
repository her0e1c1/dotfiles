FROM gcr.io/google.com/cloudsdktool/google-cloud-cli:594.0.1@sha256:a93b21b913b5707798577fdc0c1ec6487c045cd4993f4c1d162f2191af4a4e15

# Avoid installing apt recommended packages to keep the dev image smaller and reduce unused dependencies
# Add common dev helpers for JSON/YAML inspection and repo-local environment loading
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        default-mysql-client \
        direnv \
        jq \
        yq \
    && rm -rf /var/lib/apt/lists/*
