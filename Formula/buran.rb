class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.2.1"
  license "Apache-2.0"

  on_macos do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-macos-amd64.tar.gz"
      sha256 "bdb8f6288bcd231d72836f992d483760d4f09cf7963a6ceaf80fcd6dca06ef2e"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-macos-arm64.tar.gz"
      sha256 "bc69fc45dfaaac85e5cb7000685677eeaa099e1e17470247386a94e40a8c6b83"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-amd64.tar.gz"
      sha256 "8a8bedffccffa7f81009f133abba33505d5ba8208ad755cf9e736fe24b82243b"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-arm64.tar.gz"
      sha256 "284f6cade90cb5657415cc8527d028fd1116802657d7361971f7cb6eff531946"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
