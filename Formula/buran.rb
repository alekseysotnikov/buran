class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.2.2"
  license "MIT"

  on_macos do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-macos-amd64.tar.gz"
      sha256 "991cd0553529260a9fc0a43d2b172f30b4e999a046f9b142ec6a42c5636b7061"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-macos-arm64.tar.gz"
      sha256 "1f8f7802434a9e663da59efb843467ae0f6dfb6a6e1ed5a0b8b1e23bed5c51bf"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-linux-amd64.tar.gz"
      sha256 "67dcc8f864e2fa8ab54cb6f5e603271f97ae4c52a83b717b0d1e541157e8bd52"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-linux-arm64.tar.gz"
      sha256 "18d3e60c0029f7bdf66de23ece246b60bd9a03050478c791e859f7cc5905a9e1"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
