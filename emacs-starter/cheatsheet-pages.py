"""Count the pages an HTML file prints to, on A4 and on Letter.

    python3 -I cheatsheet-pages.py cheatsheet.html [PDF_DIR]

Exits 0 when both are one page, non-zero otherwise.  The PDFs are kept
only when PDF_DIR is given.  Needs Firefox on PATH; drives a headless one
with a throwaway profile over Marionette, its remote-control protocol.
"""
import base64, json, pathlib, re, signal, socket, subprocess, sys, tempfile, time

PAPERS = {"A4": (21.0, 29.7), "Letter": (21.59, 27.94)}  # width, height in cm


def print_pdfs(html):
    """Return {paper name: PDF bytes} for HTML as Firefox prints it."""
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as profile:
        # Port 0: Firefox picks a free one and writes it into the profile,
        # so we cannot end up talking to some other Firefox.
        pathlib.Path(profile, "user.js").write_text('user_pref("marionette.port", 0);\n')
        firefox = subprocess.Popen(
            ["firefox", "--headless", "--marionette", "--no-remote", "--profile", profile],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        try:
            port_file = pathlib.Path(profile, "MarionetteActivePort")
            deadline = time.monotonic() + 30
            while not (port_file.exists() and port_file.read_text().strip()):
                if firefox.poll() is not None or time.monotonic() > deadline:
                    raise RuntimeError("Firefox did not start Marionette")
                time.sleep(0.1)
            port = int(port_file.read_text())
            with socket.create_connection(("127.0.0.1", port), timeout=60) as sock:
                return drive(sock.makefile("rwb"), html)
        finally:
            firefox.terminate()
            firefox.wait(timeout=30)


def drive(stream, html):
    """Load HTML and print it once per paper size."""
    def receive():
        # A message is its length in digits, a colon, then that much JSON.
        length = b""
        while (char := stream.read(1)) != b":":
            if not char:
                raise RuntimeError("Firefox closed the connection")
            length += char
        return json.loads(stream.read(int(length)))

    def call(name, params):
        message = json.dumps([0, 1, name, params]).encode()
        stream.write(str(len(message)).encode() + b":" + message)
        stream.flush()
        _, _, error, result = receive()
        if error:
            raise RuntimeError(error)
        return result

    receive()  # greeting
    call("WebDriver:NewSession", {})
    call("WebDriver:Navigate", {"url": html.as_uri()})
    pdfs = {}
    for paper, (width, height) in PAPERS.items():
        result = call("WebDriver:Print", {"page": {"width": width, "height": height},
                                          "shrinkToFit": False, "background": True})
        pdfs[paper] = base64.b64decode(result["value"])
    return pdfs


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit("usage: cheatsheet-pages.py HTML [PDF_DIR]")
    html = pathlib.Path(sys.argv[1]).resolve()
    if not html.is_file():
        # Firefox would print its one-page error screen, which passes.
        sys.exit(f"no such file: {sys.argv[1]}")
    # Without this a plain kill would leave the headless Firefox running.
    signal.signal(signal.SIGTERM, lambda *_: sys.exit("terminated"))
    pdfs = print_pdfs(html)
    if len(sys.argv) == 3:
        out = pathlib.Path(sys.argv[2])
        out.mkdir(parents=True, exist_ok=True)
        for paper, pdf in pdfs.items():
            (out / f"{html.stem}-{paper}.pdf").write_bytes(pdf)
    pages = {paper: len(re.findall(rb"/Type\s*/Page\b", pdf)) for paper, pdf in pdfs.items()}
    for paper, count in pages.items():
        print(f"{paper} pages: {count}")
    sys.exit(0 if all(count == 1 for count in pages.values()) else 1)


if __name__ == "__main__":
    main()
