class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.2.1"
  license "Apache-2.0"

  on_macos do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-macos-amd64.tar.gz"
      sha256 "432e527c18e36551486fa8a08221b2d7a8e447d947bfe06f7b9fd6d55b63777f"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-macos-arm64.tar.gz"
      sha256 "280e69ce090a968c3da1bbbeca00b8ef3f7dea8c9a2bb3b48bb3199532d2b7cf"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-amd64.tar.gz"
      sha256 "09442ef11cfbdd34f8d42cc003548ff33bccc81dc266acdfc2fd1578c2857e94"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-arm64.tar.gz"
      sha256 "628cf2f99dcd96932af025e3bc61e3331b71e6eb6804f0ea7dd970b91198368e"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
