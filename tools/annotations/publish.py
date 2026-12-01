"""Publish immutable geneset files before updating the public OSS index."""
import argparse
from datetime import date
import hashlib
import json
import os
from pathlib import Path
import re
from urllib.error import HTTPError
from urllib.request import Request, urlopen

BUCKET = "genekitr-china"
PUBLIC = f"https://{BUCKET}.oss-accelerate.aliyuncs.com"
PREFIXES = ("anno/geneset/v1/staging", "anno/geneset/v1")
SOURCES = ("go", "hpo", "reactome", "wikipathway")


def sha256(data):
    return hashlib.sha256(data).hexdigest()


def validate_manifest(index, source):
    files = index["files"]
    version = sha256(json.dumps(files, sort_keys=True).encode())[:12]
    if (index["schema_version"] != 1 or index["source"] != source
            or date.fromisoformat(index["date"]).isoformat() != index["date"]
            or index["version"] != version or not files
            or not all((re.fullmatch(r"[A-Za-z0-9_-]+(/[A-Za-z0-9_-]+)*\.fst", name)
                        or (source == "hpo" and name == "genes_to_phenotype.txt"))
                       and re.fullmatch(r"[0-9a-f]{64}", checksum)
                       for name, checksum in files.items())):
        raise ValueError(f"Invalid manifest for {source}")


def public_read(key):
    request = Request(f"{PUBLIC}/{key}", headers={"Cache-Control": "no-cache"})
    with urlopen(request, timeout=90) as response:
        return response.read()


def publish(snapshot, prefix, source, bucket, read_public):
    manifest = (snapshot / "manifest.json").read_bytes()
    index = json.loads(manifest)
    validate_manifest(index, source)
    root = f"{prefix}/{source}"
    latest = f"{root}/latest.json"
    try:
        previous = json.loads(read_public(latest))
        validate_manifest(previous, source)
    except HTTPError as exc:
        if exc.code != 404:
            raise
        previous = None
    if previous:
        if previous["date"] > index["date"]:
            raise ValueError(f"A newer snapshot is already published for {source}")
        if previous["version"] == index["version"]:
            print(f"{source} content unchanged ({previous['date']}-{previous['version']})")
            return
        if missing := previous["files"].keys() - index["files"].keys():
            raise ValueError(f"Candidate for {source} has lost {sorted(missing)}")

    blobs = {}
    for filename, checksum in index["files"].items():
        data = (snapshot / filename).read_bytes()
        if sha256(data) != checksum:
            raise ValueError(f"Checksum mismatch for {filename}")
        blobs[filename] = data

    release = f"{root}/releases/{index['date']}-{index['version']}"
    blobs["manifest.json"] = manifest
    for filename, data in blobs.items():
        key = f"{release}/{filename}"
        content_type = "application/json" if filename == "manifest.json" else "application/octet-stream"
        try:
            bucket.put_object(key, data, headers={
                "Content-Type": content_type,
                "Cache-Control": "public, max-age=31536000, immutable",
                "x-oss-forbid-overwrite": "true",
            })
        except Exception as exc:
            if getattr(exc, "code", None) != "FileAlreadyExists":
                raise
        stored = read_public(key)
        if filename == "manifest.json":
            stored_index = json.loads(stored)
            validate_manifest(stored_index, source)
            if any(stored_index[field] != index[field] for field in ("date", "files", "version")):
                raise ValueError(f"Public manifest does not match {key}")
            manifest = stored
        elif sha256(stored) != index["files"][filename]:
            raise ValueError(f"Public readback did not match {key}")

    bucket.put_object(latest, manifest, headers={
        "Content-Type": "application/json", "Cache-Control": "no-cache, max-age=0",
    })
    if read_public(latest) != manifest:
        raise ValueError(f"Public index did not reflect the published version for {source}")
    print(f"Published {source} {index['date']}-{index['version']}")


def main():
    import oss2

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("snapshot", type=Path)
    parser.add_argument("prefix", choices=PREFIXES)
    parser.add_argument("source", choices=SOURCES)
    args = parser.parse_args()

    auth = oss2.StsAuth(os.environ["ALIBABA_CLOUD_ACCESS_KEY_ID"],
                        os.environ["ALIBABA_CLOUD_ACCESS_KEY_SECRET"],
                        os.environ["ALIBABA_CLOUD_SECURITY_TOKEN"])
    bucket = oss2.Bucket(auth, "https://oss-cn-shenzhen.aliyuncs.com", BUCKET)
    publish(args.snapshot, args.prefix, args.source, bucket, public_read)


if __name__ == "__main__":
    main()
