# geneset annotation updates

GitHub Actions builds snapshots at 03:25 Beijing time on the fifth day of
each month and supports manual runs. Each source is built separately. The
publisher verifies SHA-256 checksums before updating the matching OSS
"latest.json". Identical content keeps its published date and version.
A failed build or upload leaves the affected source's previous index available.

## Sources checked on 2026-12-01

| Dataset | Upstream and handling |
| --- | --- |
| GO | The PANTHER "current_release" mirror still served 19.0 in this check, and the [numbered release directory](https://data.pantherdb.org/ftp/sequence_classifications/) also listed 20.0. The new snapshots use [UniProt GOA GAF](https://ftp.ebi.ac.uk/pub/databases/GO/goa/) with [GO Basic](https://github.com/geneontology/go-ontology/releases) for human, mouse and rat. They use gene symbols, exclude negated annotations, and expand within each ontology through "is_a" and "part_of". The GOA data and earlier PANTHER plus OrgDb snapshot can give different enrichment results. Other species use the legacy files. [GO citation and license](https://geneontology.org/docs/go-citation-policy/) |
| WikiPathways | [Official current GMT](https://data.wikipathways.org/current/gmt/) returned the 2026-11-10 release for the 16 organisms in the package. [CC0](https://github.com/wikipathways/wikipathways-database/blob/main/LICENSE.md) |
| Reactome | The [www download](https://www.reactome.org/download/current/NCBI2Reactome_All_Levels.txt?download=1) supplied the NCBI mapping for all 11 packaged species. The manifest records the upstream file timestamp when available. [Reactome data license](https://reactome.org/license) |
| HPO | Added "getHgDisease('hpo')" using the unmodified [upstream genes_to_phenotype.txt](https://github.com/obophenotype/human-phenotype-ontology/releases) and its tagged release. The R client builds the term and gene tables on read. [HPO license and acknowledgement](https://human-phenotype-ontology.github.io/license.html) |
| KEGG | Uses legacy files. Public OSS redistribution should be covered by a service provider license. [KEGG legal terms](https://www.kegg.jp/kegg/legal.html) |
| MSigDB | Uses legacy files. Current releases include upstream collections with separate terms. [MSigDB license](https://www.gsea-msigdb.org/gsea/msigdb_license_terms.jsp) |
| Enrichr | Uses legacy files. The [library index](https://maayanlab.cloud/Enrichr/datasetStatistics) and GMT endpoint responded. For public mirroring, check the terms for each constituent library. |
| MeSH | Uses legacy files. The old ASCII download redirects to an error page. NLM offers [current XML descriptors](https://nlmpubs.nlm.nih.gov/projects/mesh/MESH_FILES/xmlmesh/) and NCBI offers [gene2pubmed](https://ftp.ncbi.nlm.nih.gov/gene/DATA/gene2pubmed.gz), which are inputs for a new gene-to-descriptor build. Gendoo and RBBH use distinct association methods. |
| Disease Ontology and NCG | Use legacy files. The JensenLab associations returned 403, and the [NCG site](http://network-cancer-genes.org/) returned a maintenance page. |
| DisGeNET and COVID-19 | Use legacy files. The legacy DisGeNET archive URL returned HTML and the [current API](https://www.disgenet.org/api/) requires authentication. The Ma'ayan Lab [COVID-19 GMT](https://maayanlab.cloud/covid19/genesets.gmt) responded. |

## Enable OSS publishing

The job uses GitHub OIDC and the "genekitr-china" bucket in "cn-shenzhen".
Use the existing GitHub OIDC provider or create one with issuer
"https://token.actions.githubusercontent.com" and audience "sts.aliyuncs.com".
Create a RAM role with that issuer and audience and an exact trust condition
for the current geneset repository subject
"repo:GangLiLab/geneset:ref:refs/heads/master". The genekitr role's trust
references its own repository subject.

Grant that role "oss:GetObject" and "oss:PutObject" on
"acs:oss:*:*:genekitr-china/anno/geneset/v1/staging/*". The bucket policy
must permit public "oss:GetObject" under that prefix so that the publisher and
clients can verify the uploaded files.

Set these repository variables under **Settings → Secrets and variables →
Actions**.

| Variable | Value |
| --- | --- |
| GENESET_OSS_ROLE_ARN | ARN of the geneset publisher role |
| GENESET_OSS_OIDC_PROVIDER_ARN | ARN of the GitHub OIDC provider |
| GENESET_OSS_PUBLISH_PREFIX | "anno/geneset/v1/staging" for the initial publication |

Run **Refresh geneset annotations** on "master". Then test a development
installation using the staging URL.

    options(geneset.annotation_url = paste0(
      "https://genekitr-china.oss-accelerate.aliyuncs.com/",
      "anno/geneset/v1/staging"
    ))
    geneset::getWiki("human")
    geneset::getHgDisease("hpo")

For production, grant corresponding access to "anno/geneset/v1/*" and set
"GENESET_OSS_PUBLISH_PREFIX" to "anno/geneset/v1". That is the default R
endpoint. File paths under "releases/<date>-<version>/" can be used to reproduce
a result with "geneset.annotation_versions".

Build a local candidate using Python 3.10 or later and R with the "fst"
package. The output directory must be new.

    TZ=Asia/Shanghai python3 -B tools/annotations/refresh.py wikipathway snapshot-wiki
