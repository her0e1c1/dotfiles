# Terraform is copied from its official image instead of installed from an apt repository.
FROM hashicorp/terraform:1.17.3 AS terraform

FROM gcr.io/google.com/cloudsdktool/google-cloud-cli:594.0.1

# Avoid installing apt recommended packages to keep the dev image smaller and reduce unused dependencies
# Add common dev helpers for JSON/YAML inspection and repo-local environment loading
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
        default-mysql-client \
        direnv \
        jq \
        yq \
    && rm -rf /var/lib/apt/lists/*

COPY --from=terraform /bin/terraform /usr/local/bin/terraform
