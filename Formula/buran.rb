class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.3.0"
  license "MIT"

  on_macos do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.3.0/buran-0.3.0-macos-amd64.tar.gz"
      sha256 "1299a33e8594ab2f81a63aeeebf7d73cef231f0e9c1d8761e9c80179c091c4bb"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.3.0/buran-0.3.0-macos-arm64.tar.gz"
      sha256 "e17c59be1c3aa4cb88b742ec6d2419e65608ffd6ae6c0a7822fe328f7a591759"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.3.0/buran-0.3.0-linux-amd64.tar.gz"
      sha256 "8f4ff472190073935bf05f123af248d264ca90a89390b89ac77861563faa533a"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.3.0/buran-0.3.0-linux-arm64.tar.gz"
      sha256 "42192e22a27a7639af9564baf8543750d7efca84dca3b70b686add6dbdaed810"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
