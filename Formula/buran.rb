class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.2.1"
  license "Apache-2.0"

  on_macos do
    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-macos-arm64.tar.gz"
      sha256 "480b30ef13786e11f20507294baa99410fd97e1a7f4bad7973180ab0e0786ecc"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-amd64.tar.gz"
      sha256 "6172ded8aee7f011fa200dbba97edf3967a742817d9fd5211667e68878599d29"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.1/buran-0.2.1-linux-arm64.tar.gz"
      sha256 "6e0026302db7ace2f28d177b77d96834f33613d7bb6d5b9efe89ef3e341c6565"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
