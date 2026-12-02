<!-- Overview of the Docker Hub repository xorgo/deskew, uploaded by .github/workflows/docker.yml
     on every image push. Links must be absolute. -->

# Deskew

Deskew is a command line tool for straightening scanned text documents. It finds the skew angle
of the text lines and rotates the page so they are level. When the angle cannot be trusted (blank
page, no text lines), the page is left as it is.

- Source, documentation, downloads for Windows, macOS and Linux: <https://github.com/galfar/deskew>
- Home page: <https://galfar.vevb.net/deskew>
- The same image is also on GitHub Container Registry as `ghcr.io/galfar/deskew`.

## Tags and platforms

- `latest` and version tags (`1.35`, ...), one per release
- `linux/amd64` and `linux/arm64`

The image is Debian slim with the Deskew command line tool (no GUI) and libjpeg-turbo, libtiff
and libwebp, so WebP output works as well.

## How to use

The working directory in the container is `/data`. Mount the folder with your images there and
run as your own user, so the output files are not owned by root:

```bash
docker run --rm -v "$PWD:/data" --user "$(id -u):$(id -g)" xorgo/deskew -o out.png scan.png
```

Fill the corners around the rotated page with white and allow skew up to 15 degrees:

```bash
docker run --rm -v "$PWD:/data" --user "$(id -u):$(id -g)" xorgo/deskew -b FFFFFF -a 15 -o out.tif scan.tif
```

Only detect the skew angle and print a JSON report, nothing is written:

```bash
docker run --rm -v "$PWD:/data" xorgo/deskew -g d -s j scan.png
```

Without arguments the image prints the help with all options:

```bash
docker run --rm xorgo/deskew
```

On Windows in PowerShell, use `-v "${PWD}:/data"` and leave out `--user`.

Supported file formats, input: BMP, JPEG, PNG, GIF, QOI, TGA, PBM, PGM, PPM, TIFF, WEBP;
output: BMP, JPEG, PNG, GIF, QOI, TGA, PGM, PPM, TIFF, WEBP. All options and the JSON report
are described in [Usage](https://github.com/galfar/deskew/blob/master/Docs/Usage.md).

## License

Deskew is licensed under the [Mozilla Public License 2.0](https://github.com/galfar/deskew/blob/master/LICENSE).
