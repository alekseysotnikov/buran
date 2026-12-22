class Buran < Formula
  desc "RSS/Atom feed CLI (standalone native binary)"
  homepage "https://github.com/alekseysotnikov/buran"
  version "0.2.2"
  license "MIT"

  on_macos do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-macos-amd64.tar.gz"
      sha256 "acf97813549917061f30aade2c72c9a0835ee49647e0f7a69e875a768c888042"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-macos-arm64.tar.gz"
      sha256 "5cab427350ba03d32db8d052d79d13c4e7a302348fdd66f73c7a999f3cdedc59"
    end
  end

  on_linux do
    on_intel do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-linux-amd64.tar.gz"
      sha256 "b23f67843e8299422bdfa5d35065197ec66bc7f2e1e6548d77b2c30567212442"
    end

    on_arm do
      url "https://github.com/alekseysotnikov/buran/releases/download/0.2.2/buran-0.2.2-linux-arm64.tar.gz"
      sha256 "eabe5df514f0b8ec3d75b36fc1b642952d6cb15546a15d980507b918fc1369e2"
    end
  end

  def install
    bin.install "buran"
  end

  test do
    assert_match "buran #{version}", shell_output("#{bin}/buran --version")
  end
end
