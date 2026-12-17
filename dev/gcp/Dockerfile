FROM gcr.io/google.com/cloudsdktool/google-cloud-cli:596.0.0

# Avoid installing apt recommended packages to keep the dev image smaller and reduce unused dependencies
# Add common dev helpers for JSON/YAML inspection
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        default-mysql-client \
        jq \
        yq \
    && rm -rf /var/lib/apt/lists/*
