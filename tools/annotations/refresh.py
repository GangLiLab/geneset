"""Build an annotation release from public upstream files."""
import argparse
from collections import defaultdict
import csv
from datetime import date, datetime
from email.utils import parsedate_to_datetime
from functools import cache
import gzip
import hashlib
from http.client import HTTPException
from itertools import groupby
import json
from pathlib import Path
import re
import shutil
import subprocess
from tempfile import TemporaryDirectory
import time
from urllib.request import Request, urlopen

TOOLS = Path(__file__).resolve().parent
ROOT = TOOLS.parent.parent
WIKI = "https://data.wikipathways.org/current/gmt/"
REACTOME = "https://www.reactome.org/download/current/NCBI2Reactome_All_Levels.txt"
HPO_RELEASES = "https://api.github.com/repos/obophenotype/human-phenotype-ontology/releases/latest"
GO_RELEASES = "https://api.github.com/repos/geneontology/go-ontology/releases/latest"
GOA = "https://ftp.ebi.ac.uk/pub/databases/GO/goa/"
GO_SPECIES = {"human": "9606", "mouse": "10090", "rat": "10116"}


def fetch(url, file):
    for attempt in range(3):
        try:
            request = Request(url, headers={"User-Agent": "curl/8.0"})
            with urlopen(request, timeout=90) as response, file.open("wb") as output:
                if "text/html" in response.headers.get("Content-Type", "") and url != WIKI:
                    raise ValueError(f"Expected data, received HTML from {url}")
                shutil.copyfileobj(response, output, length=1024 * 1024)
                expected_size = response.headers.get("Content-Length")
                if expected_size and output.tell() != int(expected_size):
                    raise ValueError(f"Incomplete upstream file from {url}")
                if output.tell() == 0:
                    raise ValueError(f"Empty upstream file from {url}")
                return response.headers.get("Last-Modified")
        except (OSError, HTTPException, ValueError) as exc:
            if attempt == 2:
                raise RuntimeError(f"Could not retrieve {url}") from exc
            time.sleep(2 ** attempt)


def species(dataset):
    lines = subprocess.check_output(
        ["Rscript", str(TOOLS / "write-fst.R"), str(ROOT), dataset], text=True
    ).splitlines()
    return [name.replace(" ", "_") for name in lines]


def write_tables(target, stem, pairs, names):
    if not pairs or not names or {key for key, _ in pairs} != set(names):
        raise ValueError(f"Empty data or unmatched terms in {stem}")
    if any(not gene or not term for term, gene in pairs) or any(not name for name in names.values()):
        raise ValueError(f"Empty term, name or gene in {stem}")
    for suffix, column, rows in (
        ("geneset", "gene", pairs),
        ("geneset_name", "name", names.items()),
    ):
        path = target / f"{stem}_{suffix}.tsv"
        path.parent.mkdir(parents=True, exist_ok=True)
        with path.open("w", encoding="utf-8", newline="") as handle:
            writer = csv.writer(handle, delimiter="\t", lineterminator="\n")
            writer.writerow(("id", column))
            writer.writerows(sorted(rows))


def wikipathway(work, target):
    index = work / "wiki.html"
    fetch(WIKI, index)
    matches = re.findall(r'href="(wikipathways-(\d{8})-gmt-([A-Za-z_]+)\.gmt)"', index.read_text())
    if not matches:
        raise ValueError("No WikiPathways GMT files found")
    version = max(release for _, release, _ in matches)
    files = {name: filename for filename, release, name in matches if release == version}
    expected = species("wiki_org")
    if missing := set(expected) - files.keys():
        raise ValueError(f"WikiPathways release {version} lacks {sorted(missing)}")
    for organism in expected:
        path = work / files[organism]
        fetch(WIKI + path.name, path)
        pairs, names = set(), {}
        with path.open(encoding="utf-8") as handle:
            for line in handle:
                fields = line.rstrip("\r\n").split("\t")
                header = fields[0].split("%")
                if (len(header) != 4 or header[1] != f"WikiPathways_{version}"
                        or not re.fullmatch(r"WP\d+", header[2])
                        or header[3].replace(" ", "_") != organism
                        or not fields[1].startswith("https://www.wikipathways.org/")):
                    raise ValueError(f"Unexpected GMT record in {path.name}")
                name, _, term, _ = header
                genes = {gene for gene in fields[2:] if gene}
                if not genes:
                    continue
                if not all(gene.isascii() and gene.isdigit() for gene in genes):
                    raise ValueError(f"Unexpected gene ID in {path.name}")
                names.setdefault(term, name)
                pairs.update((term, gene) for gene in genes)
        write_tables(target, organism, pairs, names)
    return {"version": version, "url": WIKI}


def reactome(work, target):
    path = work / "reactome.tsv"
    url = REACTOME + "?download=1"
    try:
        modified = fetch(url, path)
    except RuntimeError:
        url = REACTOME.replace("www.", "")
        modified = fetch(url, path)
    expected = set(species("reactome_org"))
    pairs, names = defaultdict(set), defaultdict(dict)
    with path.open(encoding="utf-8") as handle:
        for line in handle:
            gene, term, _, name, _, organism = line.rstrip("\r\n").split("\t")
            organism = organism.replace(" ", "_")
            if organism not in expected:
                continue
            if not re.fullmatch(r"[A-Za-z0-9_.]+", gene) or not re.fullmatch(r"R-[A-Z]+-\d+", term):
                raise ValueError("Unexpected gene or pathway ID in the Reactome mapping")
            pairs[organism].add((term, gene))
            names[organism].setdefault(term, name)
    if missing := expected - pairs.keys():
        raise ValueError(f"Reactome mapping lacks {sorted(missing)}")
    for organism in expected:
        write_tables(target, organism, pairs[organism], names[organism])
    upstream = {"url": url}
    if modified:
        upstream["file_date"] = parsedate_to_datetime(modified).date().isoformat()
    return upstream


def github_asset(work, api, name):
    info = work / "github-release.json"
    fetch(api, info)
    release = json.loads(info.read_text())
    url, = (asset["browser_download_url"] for asset in release["assets"] if asset["name"] == name)
    path = work / name
    fetch(url, path)
    return path, {"version": release["tag_name"], "url": url}


def hpo(work, target):
    path, upstream = github_asset(work, HPO_RELEASES, "genes_to_phenotype.txt")
    pairs, names = set(), {}
    with path.open(encoding="utf-8") as handle:
        rows = csv.DictReader(handle, delimiter="\t")
        if not {"hpo_id", "hpo_name", "ncbi_gene_id"}.issubset(rows.fieldnames or []):
            raise ValueError("Unexpected HPO annotation columns")
        for row in rows:
            term, gene = row["hpo_id"], row["ncbi_gene_id"]
            if not re.fullmatch(r"HP:\d{7}", term) or not re.fullmatch(r"[1-9]\d*", gene):
                raise ValueError("Unexpected gene or phenotype identifier in HPO")
            pairs.add((term, gene))
            names.setdefault(term, row["hpo_name"])
    if len(names) < 1000:
        raise ValueError("HPO mapping has fewer than 1000 phenotypes")
    target.mkdir()
    shutil.copyfile(path, target / path.name)
    return upstream


def go_terms(path):
    terms, aliases = {}, {}
    fields = None
    with path.open(encoding="utf-8") as handle:
        for line in handle:
            line = line.rstrip()
            if line == "[Term]":
                fields = defaultdict(list)
            elif not line and fields is not None:
                if fields["is_obsolete"] != ["true"]:
                    term, = fields["id"]
                    name, = fields["name"]
                    ont, = fields["namespace"]
                    parents = [parent.split()[0] for parent in fields["is_a"]]
                    parents.extend(rel.split()[1] for rel in fields["relationship"] if rel.startswith("part_of "))
                    terms[term] = (name, ont, parents)
                    aliases.update((alias, term) for alias in fields["alt_id"])
                fields = None
            elif fields is not None:
                key, _, value = line.partition(": ")
                fields[key].append(value)
    return terms, aliases


def go(work, target):
    ontology, upstream = github_asset(work, GO_RELEASES, "go-basic.obo")
    terms, aliases = go_terms(ontology)
    ontologies = {"P": ("bp", "biological_process"), "F": ("mf", "molecular_function"),
                  "C": ("cc", "cellular_component")}

    @cache
    def ancestors(term):
        namespace = terms[term][1]
        return frozenset({term}).union(*(ancestors(parent) for parent in terms[term][2]
                                        if parent in terms and terms[parent][1] == namespace))

    upstream["annotations"] = {}
    for organism, taxon in GO_SPECIES.items():
        basename = f"goa_{organism}.gaf.gz"
        path = work / basename
        url = f"{GOA}{organism.upper()}/{basename}"
        fetch(url, path)
        pairs = defaultdict(set)
        generated, observed, missing = "", 0, 0
        missing_terms = set()
        with gzip.open(path, "rt", encoding="utf-8") as handle:
            for line in handle:
                if line.startswith("!"):
                    if line.startswith("!date-generated:"):
                        generated = line.split()[1]
                    continue
                fields = line.rstrip("\r\n").split("\t")
                if len(fields) != 17:
                    raise ValueError(f"Unexpected GAF columns for {organism}")
                _, _, symbol, qualifier, term, _, _, _, aspect, _, _, _, taxa = fields[:13]
                if "NOT" in qualifier.split("|") or taxa.split("|")[0] != f"taxon:{taxon}":
                    continue
                observed += 1
                term = aliases.get(term, term)
                if term not in terms:
                    missing += 1
                    missing_terms.add(term)
                    continue
                ont, namespace = ontologies[aspect]
                if not symbol or terms[term][1] != namespace:
                    raise ValueError(f"Unexpected GAF symbol or ontology for {organism}")
                pairs[ont].update((ancestor, symbol) for ancestor in ancestors(term))
        date.fromisoformat(generated)
        if observed < 1000 or missing / observed > 0.01:
            raise ValueError(f"Unexpected GO coverage for {organism}: {observed=}, {missing=}, "
                             f"examples={sorted(missing_terms)[:12]}")
        upstream["annotations"][organism] = {"date": generated, "url": url, "unmapped_rows": missing,
                                               "annotation_rows": observed}
        for ont, _ in ontologies.values():
            names = {term: terms[term][0] for term, _ in pairs[ont]}
            write_tables(target, f"{ont}/{organism}_{ont}", pairs[ont], names)
    return upstream


# The license URL also supplies attribution information to package users.
BUILDERS = {
    "go": (go, "https://geneontology.org/docs/go-citation-policy/"),
    "wikipathway": (wikipathway, "https://github.com/wikipathways/wikipathways-database/blob/main/LICENSE.md"),
    "reactome": (reactome, "https://reactome.org/license"),
    "hpo": (hpo, "https://human-phenotype-ontology.github.io/license.html"),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", choices=BUILDERS)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    builder, license_url = BUILDERS[args.source]
    output = args.output.resolve()
    output.mkdir()
    with TemporaryDirectory(prefix="geneset-refresh-") as tmp:
        work = Path(tmp)
        tables = work / "tables"
        upstream = builder(work, tables)
        if args.source == "hpo":
            shutil.copyfile(tables / "genes_to_phenotype.txt", output / "genes_to_phenotype.txt")
        else:
            subprocess.run(["Rscript", str(TOOLS / "write-fst.R"), str(tables), str(output)],
                           check=True)
    files = {
        path.relative_to(output).as_posix(): hashlib.sha256(path.read_bytes()).hexdigest()
        for path in sorted(output.rglob("*")) if path.is_file()
    }
    if not files:
        raise ValueError("No annotation files were generated")
    version = hashlib.sha256(json.dumps(files, sort_keys=True).encode()).hexdigest()[:12]
    manifest = {"schema_version": 1, "source": args.source, "date": datetime.now().astimezone().date().isoformat(),
                "version": version, "upstream": upstream, "license": license_url, "files": files}
    (output / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    print(f"{args.source} {manifest['date']}-{version}: {len(files)} files")


if __name__ == "__main__":
    main()
