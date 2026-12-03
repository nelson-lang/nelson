#!/bin/bash
#
# Nelson - Installation script for Ubuntu 24.04 dependencies
# This script installs all required dependencies to build Nelson from source
#

set -e  # Exit immediately if a command exits with a non-zero status
set -o pipefail  # Return value of a pipeline is the value of the last command
# never wait on a dpkg or needrestart prompt, a CI job would hang until its timeout
export DEBIAN_FRONTEND=noninteractive
export NEEDRESTART_MODE=a

# Function to print messages
print_status() {
    echo -e "\n===> $1"
}

# Check if running as root
if [ "$(id -u)" -ne 0 ]; then
    echo "This script must be run as root or with sudo privileges."
    exit 1
fi

print_status "Nelson - Installation script for Ubuntu 24.04 dependencies (minimal build)"

if [ "$GITHUB_ACTIONS" = "true" ]; then
    # Remove existing Firefox installation (temporary workaround, CI issue)
    print_status "Removing existing Firefox installation"
    snap remove firefox || true  # Ignore errors if Firefox is not installed via snap
    apt-get remove --purge -y firefox || true
fi

print_status "Updating package lists"
apt-get update --fix-missing -y

# the GitHub runner image is already current, the upgrade costs minutes and can prompt
if [ "$GITHUB_ACTIONS" != "true" ]; then
    print_status "Upgrading existing packages"
    apt-get upgrade -y
fi

# Just 1.33 or higher is required: Ubuntu 24.04 ships 1.21 and snapd hangs on runners.
# A pinned release asset is fetched directly: the official installer asks api.github.com
# for the latest tag, which runners hit with HTTP 403 once the anonymous rate limit is spent.
print_status "Installing Just"
just_version=1.59.0
curl --proto "=https" --tlsv1.2 -sSfL --retry 3 \
  "https://github.com/casey/just/releases/download/${just_version}/just-${just_version}-$(uname -m)-unknown-linux-musl.tar.gz" \
  | tar -xz -C /usr/local/bin just

# Text is measured with the metrics of Arial, Times and Courier, which the Liberation fonts share.
print_status "Installing Liberation fonts"
apt-get install -y fonts-liberation2 || apt-get install -y fonts-liberation

print_status "Installing build tools"
apt-get install -y build-essential ninja-build autotools-dev libtool automake \
                   pkg-config curl ca-certificates

# Install clang-format-20 (static binary on amd64, fallback to apt otherwise)
arch=$(uname -m)
if [ "$arch" = "x86_64" ]; then
  print_status "Installing clang-format-20 (static binary)"
  curl -fsSL -o /usr/local/bin/clang-format-20 \
    https://github.com/muttleyxd/clang-tools-static-binaries/releases/download/master-796e77c/clang-format-20_linux-amd64
  chmod +x /usr/local/bin/clang-format-20
  ln -sf /usr/local/bin/clang-format-20 /usr/local/bin/clang-format
else
  print_status "Installing clang-format-20 from apt"
  apt-get install -y clang-format-20
fi

print_status "Installing Rust toolchain"
if ! command -v rustup &>/dev/null; then
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y
    export PATH="$HOME/.cargo/bin:$PATH"
else
    rustup update stable
fi

print_status "Installing Node.js with nvm"
# This installer runs as root (for apt), but nvm installs Node.js per user.
# When invoked through sudo, install Node.js for the invoking user so a later
# cmake run (as that user) finds ~/.nvm instead of root's home.
if [ -n "${SUDO_USER:-}" ] && [ "$SUDO_USER" != "root" ]; then
    sudo -u "$SUDO_USER" -H bash "$(dirname "$0")/install-node-nvm.sh" || \
        print_status "WARNING: Node.js/nvm setup failed; continuing (only the GUI JS build is affected)."
else
    bash "$(dirname "$0")/install-node-nvm.sh" || \
        print_status "WARNING: Node.js/nvm setup failed; continuing (only the GUI JS build is affected)."
fi

print_status "Installing system dependencies"
apt-get install -y apt-transport-https ca-certificates gnupg software-properties-common wget \
                   libpcre2-dev

print_status "Installing math libraries"
apt-get install -y  liblapack-dev libeigen3-dev

print_status "Cleaning up"
apt-get autoremove -y
apt-get clean

print_status "All dependencies have been installed successfully!"
