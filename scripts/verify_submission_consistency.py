#!/usr/bin/env python3
"""Verify manuscript/supplement numbers against frozen final CSV tables.

The checker uses only the Python standard library.  It compares the core sample
counts, coefficients, confidence intervals, p/FDR values, and model-status
fields in the Word tables with the frozen CSV sources.  It also checks the
anonymous DOCX packages for author names, local paths, comments, tracked
changes, and identifying core metadata.
"""

from __future__ import annotations

import argparse
import csv
import json
import posixpath
import re
import sys
import zipfile
from collections import Counter
from datetime import datetime, timezone
from decimal import Decimal, InvalidOperation
from pathlib import Path
from xml.etree import ElementTree as ET


W = "{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"
CP = "{http://schemas.openxmlformats.org/package/2006/metadata/core-properties}"
DC = "{http://purl.org/dc/elements/1.1/}"


def compact(text: str) -> str:
    return " ".join((text or "").replace("\u00a0", " ").split())


def canonical(text: str) -> str:
    value = compact(text).replace("−", "-").replace("–", "-").replace("—", "--")
    value = value.replace("×", "x")
    value = value.replace("χ²", "chi-square").replace("Δ", "delta ")
    numeric = re.compile(r"(?<![\w.])-?(?:\d[\d,]*\.\d+|\.\d+|\d{1,3}(?:,\d{3})+)(?![\w.])")

    def normalize_number(match: re.Match) -> str:
        token = match.group(0).replace(",", "")
        try:
            normalized = format(Decimal(token), "f")
        except InvalidOperation:
            return token
        if "." in normalized:
            normalized = normalized.rstrip("0").rstrip(".")
        normalized = re.sub(r"^(-?)0\.", r"\1.", normalized)
        return normalized

    value = numeric.sub(normalize_number, value)
    value = re.sub(r"(?<=\d)\s+to\s+(?=[-.\d])", "-", value, flags=re.I)
    return value.casefold()


def xml_text(element: ET.Element) -> str:
    return compact("".join(node.text or "" for node in element.iter(W + "t")))


def read_docx(path: Path) -> dict:
    with zipfile.ZipFile(path) as package:
        names = set(package.namelist())
        document_xml = package.read("word/document.xml")
        root = ET.fromstring(document_xml)
        body = root.find(W + "body")
        tables: list[list[list[str]]] = []
        all_text: list[str] = []

        for node in body if body is not None else []:
            if node.tag == W + "p":
                all_text.append(xml_text(node))
            elif node.tag == W + "tbl":
                parsed_rows: list[list[str]] = []
                prior_row: list[str] = []
                for tr in node.findall(W + "tr"):
                    row: list[str] = []
                    for column, tc in enumerate(tr.findall(W + "tc")):
                        text = xml_text(tc)
                        tc_pr = tc.find(W + "tcPr")
                        vmerge = tc_pr.find(W + "vMerge") if tc_pr is not None else None
                        if vmerge is not None and vmerge.get(W + "val") != "restart" and not text:
                            text = prior_row[column] if column < len(prior_row) else ""
                        row.append(text)
                    parsed_rows.append(row)
                    prior_row = row
                tables.append(parsed_rows)
                all_text.extend(cell for row in parsed_rows for cell in row)

        core = {}
        if "docProps/core.xml" in names:
            core_root = ET.fromstring(package.read("docProps/core.xml"))
            for tag, label in [
                (DC + "creator", "creator"),
                (CP + "lastModifiedBy", "lastModifiedBy"),
                (DC + "description", "description"),
                (CP + "keywords", "keywords"),
            ]:
                node = core_root.find(tag)
                core[label] = compact(node.text if node is not None else "")

        package_text = b"\n".join(
            package.read(name)
            for name in names
            if name.endswith((".xml", ".rels"))
        ).decode("utf-8", errors="ignore")

        referenced_media = set()
        for rels_name in (name for name in names if name.endswith(".rels") and "/_rels/" in name):
            rels_path = Path(rels_name)
            source_name = str(rels_path.parent.parent / rels_path.name.removesuffix(".rels"))
            if source_name not in names:
                continue
            source_root = ET.fromstring(package.read(source_name))
            used_ids = {
                value
                for node in source_root.iter()
                for attr, value in node.attrib.items()
                if "relationships" in attr
            }
            rels_root = ET.fromstring(package.read(rels_name))
            for relationship in rels_root:
                if relationship.get("Id", "") not in used_ids:
                    continue
                target = relationship.get("Target", "")
                resolved = posixpath.normpath(posixpath.join(posixpath.dirname(source_name), target))
                if resolved.startswith("word/media/"):
                    referenced_media.add(resolved)
        media_parts = {name for name in names if name.startswith("word/media/")}
        orphan_media = sorted(media_parts - referenced_media)

    return {
        "path": str(path),
        "text": compact(" ".join(all_text)),
        "tables": tables,
        "names": sorted(names),
        "core": core,
        "package_text": package_text,
        "orphan_media": orphan_media,
    }


def read_csv(path: Path) -> list[dict[str, str]]:
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return list(csv.DictReader(handle))


def portable_path(path: Path) -> str:
    """Use a repository-relative path in saved reports whenever possible."""
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(Path.cwd().resolve()))
    except ValueError:
        return resolved.name


def matching_tables(doc: dict, header: list[str]) -> list[list[list[str]]]:
    target = [canonical(value) for value in header]
    found = []
    for table in doc["tables"]:
        if not table:
            continue
        actual = [canonical(value) for value in table[0]]
        if actual == target:
            found.append(table)
    return found


def table_rows(doc: dict, header: list[str]) -> list[list[str]]:
    return [row for table in matching_tables(doc, header) for row in table[1:]]


def signatures(rows: list[list[str]], positions: list[int]) -> Counter:
    return Counter(tuple(canonical(row[i] if i < len(row) else "") for i in positions) for row in rows)


def csv_signatures(rows: list[dict[str, str]], columns: list[str]) -> Counter:
    return Counter(tuple(canonical(row.get(column, "")) for column in columns) for row in rows)


def comparison_detail(expected: Counter, actual: Counter) -> dict:
    missing = list((expected - actual).elements())
    unexpected = list((actual - expected).elements())
    return {
        "expected_rows": sum(expected.values()),
        "matched_rows": sum((expected & actual).values()),
        "missing_examples": [" | ".join(row) for row in missing[:5]],
        "unexpected_examples": [" | ".join(row) for row in unexpected[:5]],
    }


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--main", type=Path)
    parser.add_argument("--supplement", type=Path)
    parser.add_argument("--tables-root", type=Path)
    parser.add_argument("--report-json", type=Path)
    parser.add_argument("--report-md", type=Path)
    parser.add_argument(
        "--require-anonymous",
        action=argparse.BooleanOptionalAction,
        default=True,
        help="Require anonymous metadata and author-name checks (default: true).",
    )
    args = parser.parse_args()

    script = Path(__file__).resolve()
    rebuild = script.parents[1]
    project = rebuild.parents[1]
    default_main = project / "manuscript" / "Manuscript1007_revised_v3_anonymous.docx"
    default_supp = rebuild / "output" / "docx" / "Supplementary_Tables_and_Figures_publicsafe_v3.docx"
    default_tables = rebuild / "output" / "final"

    # The same script can be bundled at <public-repo>/scripts/.
    if not default_tables.exists():
        repo = script.parents[1]
        default_main = repo / "supplementary" / "Manuscript1007_revised_v3_anonymous.docx"
        default_supp = repo / "supplementary" / "Supplementary_Tables_and_Figures_publicsafe_v3.docx"
        default_tables = repo / "results" / "published-aggregate"

    main_path = (args.main or default_main).resolve()
    supp_path = (args.supplement or default_supp).resolve()
    tables_root = (args.tables_root or default_tables).resolve()
    for required in [main_path, supp_path, tables_root]:
        if not required.exists():
            parser.error(f"Required path does not exist: {required}")

    main_doc = read_docx(main_path)
    supp_doc = read_docx(supp_path)
    checks: list[dict] = []

    def add(check_id: str, passed: bool, detail: str, evidence: dict | None = None) -> None:
        checks.append(
            {
                "id": check_id,
                "status": "PASS" if passed else "FAIL",
                "detail": detail,
                "evidence": evidence or {},
            }
        )

    def locate(*parts: str) -> Path:
        candidates = [tables_root.joinpath(*parts), tables_root / parts[-1]]
        for candidate in candidates:
            if candidate.exists():
                return candidate
        raise FileNotFoundError(parts[-1])

    try:
        def compare_table(
            check_id: str,
            document: dict,
            csv_path: tuple[str, ...],
            columns: list[str] | None = None,
        ) -> None:
            source_rows = read_csv(locate(*csv_path))
            selected = columns or list(source_rows[0].keys())
            expected_rows = csv_signatures(source_rows, selected)
            actual_rows = signatures(
                table_rows(document, selected),
                list(range(len(selected))),
            )
            evidence = comparison_detail(expected_rows, actual_rows)
            add(
                check_id,
                expected_rows == actual_rows,
                f"{csv_path[-1]} matches the Word table.",
                evidence,
            )

        sample_csv = read_csv(locate("main_tables", "Table_01_sample_characteristics_completeness.csv"))
        expected = csv_signatures(sample_csv, ["Characteristic", "Value"])
        actual = signatures(table_rows(main_doc, ["Characteristic", "Value"]), [0, 1])
        detail = comparison_detail(expected, actual)
        add("main.sample_counts", expected == actual, "Main Table 1 matches the frozen CSV.", detail)

        compare_table(
            "main.descriptives_reliability",
            main_doc,
            ("main_tables", "Table_02_descriptives_reliability.csv"),
        )

        trend_csv = read_csv(locate("main_tables", "Table_03_time_trends.csv"))
        expected = csv_signatures(trend_csv, ["Variable", "B", "SE", "df", "95% CI", "p", "LR chi-square", "Delta df", "Nonlinearity p"])
        trend_header = ["Variable", "B", "SE", "df", "95% CI", "p", "LR chi-square", "Delta df", "Nonlinearity p"]
        actual = signatures(table_rows(main_doc, trend_header), list(range(9)))
        detail = comparison_detail(expected, actual)
        add("main.time_trends", expected == actual, "Main time-trend table matches the frozen CSV.", detail)
        fdr_all = all(canonical(row["FDR p"]) == "< .001" for row in trend_csv)
        fdr_phrase = "all adjusted ps < .001" in canonical(main_doc["text"])
        add("main.time_trend_fdr", fdr_all and fdr_phrase, "The main text reports the five-trend FDR result represented in the CSV.")

        primary_csv = read_csv(locate("main_tables", "Table_04_primary_within_person_effects.csv"))
        primary_header = ["Outcome", "Predictor", "B", "SE", "df", "95% CI", "p", "FDR p", "β", "β 95% CI"]
        expected = csv_signatures(primary_csv, ["Outcome", "Predictor", "B", "SE", "df", "95% CI", "p", "FDR p", "β", "β 95% CI"])
        actual = signatures(table_rows(main_doc, primary_header), list(range(10)))
        detail = comparison_detail(expected, actual)
        add("main.primary_effects", expected == actual, "Main Table 4 matches all six frozen focal-effect rows.", detail)

        s1_csv = read_csv(locate("supplement_tables", "Table_S01_sample_flow.csv"))
        s1_a = [row for row in s1_csv if row["Panel"] == "A. Sample definitions"]
        s1_bc = [row for row in s1_csv if row["Panel"] != "A. Sample definitions"]
        s1_a_columns = ["Sample", "Item", "Participants", "Planned", "Observed", "Core-complete", "Completion rate", "Notes"]
        s1_bc_columns = ["Item", "Participants", "Planned", "Observed", "Core-complete", "Completion rate", "Notes"]
        expected_a = csv_signatures(s1_a, s1_a_columns)
        actual_a = signatures(table_rows(supp_doc, s1_a_columns), list(range(len(s1_a_columns))))
        expected_bc = csv_signatures(s1_bc, s1_bc_columns)
        actual_bc = signatures(table_rows(supp_doc, s1_bc_columns), list(range(len(s1_bc_columns))))
        add(
            "supplement.sample_flow",
            expected_a == actual_a and expected_bc == actual_bc,
            "Table S1 matches the frozen CSV across its three panels.",
            {
                "panel_a": comparison_detail(expected_a, actual_a),
                "panels_bc": comparison_detail(expected_bc, actual_bc),
            },
        )
        compare_table(
            "supplement.descriptives_reliability",
            supp_doc,
            ("supplement_tables", "Table_S02_descriptives_icc_reliability.csv"),
        )

        s3_csv = read_csv(locate("supplement_tables", "Table_S03_time_trends.csv"))
        s3_header = list(s3_csv[0].keys())
        expected = csv_signatures(s3_csv, s3_header)
        actual = signatures(table_rows(supp_doc, s3_header), list(range(len(s3_header))))
        detail = comparison_detail(expected, actual)
        add("supplement.time_trends", expected == actual, "Table S3 matches the frozen CSV, including p and FDR fields.", detail)

        compare_table(
            "supplement.adjacent_day_contrasts",
            supp_doc,
            ("supplement_tables", "Table_S03b_adjacent_day_contrasts.csv"),
        )

        s4_csv = read_csv(locate("supplement_tables", "Table_S04_primary_models.csv"))
        s4_header = list(s4_csv[0].keys())
        expected = csv_signatures(s4_csv, s4_header)
        actual = signatures(table_rows(supp_doc, s4_header), list(range(len(s4_header))))
        detail = comparison_detail(expected, actual)
        add("supplement.primary_models", expected == actual, "Table S4 matches the frozen CSV, including convergence status.", detail)

        compare_table(
            "supplement.effect_sizes_r2",
            supp_doc,
            ("supplement_tables", "Table_S05_effect_sizes_r2_random_effects.csv"),
            ["Outcome", "Term", "B", "Standardized beta", "Beta 95% CI", "Marginal R2", "Conditional R2", "Random/residual SD", "Variance"],
        )

        s6_csv = read_csv(locate("supplement_tables", "Table_S06_primary_model_robustness.csv"))
        s6_columns = ["Sample", "Specification", "Outcome", "Term", "B", "95% CI", "Percent change", "Observations / participants", "Status"]
        expected = csv_signatures(s6_csv, s6_columns)
        actual = signatures(table_rows(supp_doc, s6_columns), list(range(len(s6_columns))))
        detail = comparison_detail(expected, actual)
        add("supplement.robustness_status", expected == actual, "Table S6 matches the frozen CSV, including singular/non-singular labels.", detail)

        s6b_csv = read_csv(locate("supplement_tables", "Table_S06b_cluster_jackknife_inference.csv"))
        s6b_header = list(s6b_csv[0].keys())
        expected = csv_signatures(s6b_csv, s6b_header)
        actual = signatures(table_rows(supp_doc, s6b_header), list(range(len(s6b_header))))
        detail = comparison_detail(expected, actual)
        add("supplement.cluster_jackknife", expected == actual, "Table S6b matches all six frozen cluster-jackknife rows.", detail)
        refits_ok = all(
            row["Successful / failed refits"] == "311 / 0"
            and row["Singular refits"] == "0"
            and canonical(row["FDR p"]) == "< .001"
            for row in s6b_csv
        )
        add("supplement.cluster_jackknife_status", refits_ok, "All S6b effects have 311 successful, 0 failed, 0 singular refits, and FDR p < .001.")

        compare_table(
            "supplement.missingness",
            supp_doc,
            ("supplement_tables", "Table_S07_missingness.csv"),
        )
        compare_table(
            "supplement.indirect_associations",
            supp_doc,
            ("supplement_tables", "Table_S08_indirect_associations.csv"),
        )
        compare_table(
            "supplement.exploratory_models",
            supp_doc,
            ("supplement_tables", "Table_S09_exploratory_gender_buffer_lagged.csv"),
            ["Sample", "Model", "Outcome", "Term", "B", "95% CI", "p", "FDR p", "N obs / participants", "Note"],
        )
        compare_table(
            "supplement.three_way_full_model",
            supp_doc,
            ("supplement_tables", "Table_S10_three_way_full_model.csv"),
        )
        compare_table(
            "supplement.three_way_conditional",
            supp_doc,
            ("supplement_tables", "Table_S11_three_way_conditional_effects.csv"),
        )
        compare_table(
            "supplement.three_way_robustness",
            supp_doc,
            ("supplement_tables", "Table_S12_three_way_robustness_and_support.csv"),
            ["Sample", "Specification", "Outcome", "Metric", "Value", "95% CI / range", "p", "FDR p", "Observations / participants", "Note"],
        )

        s13_csv = read_csv(locate("supplement_tables", "Table_S13_within_between_correlations.csv"))
        s13_header = list(s13_csv[0].keys())
        expected = csv_signatures(s13_csv, s13_header)
        actual = signatures(table_rows(supp_doc, s13_header), list(range(len(s13_header))))
        detail = comparison_detail(expected, actual)
        note_ok = "significance markers use bh-adjusted p values across all 20 correlations" in canonical(supp_doc["text"])
        add("supplement.correlations", expected == actual and note_ok, "Table S13 and its BH-adjusted significance note match the frozen output.", detail)
    except FileNotFoundError as exc:
        add("inputs.required_csv", False, f"Required frozen CSV is missing: {exc}")

    required_evidence_phrases = [
        "same-day statistical indirect associations through need satisfaction were detectable, but the concurrent design does not establish temporal or causal mediation",
        "gender moderation, three-way interaction, and lagged analyses were exploratory",
        "retained only as hypothesis-generating evidence",
        "it does not establish the direction or mechanism of influence",
    ]
    missing_phrases = [phrase for phrase in required_evidence_phrases if canonical(phrase) not in canonical(main_doc["text"])]
    add("reporting.evidence_levels", not missing_phrases, "Main claims preserve confirmatory/exploratory/causal boundaries.", {"missing": missing_phrases})

    risky = []
    sentence_split = re.split(r"(?<=[.!?])\s+", main_doc["text"] + " " + supp_doc["text"])
    risk_pattern = re.compile(r"\b(mediated|mediates|caused|causes|demonstrated causal|established (?:a |the )?mechanism|proved (?:a |the )?mechanism)\b", re.I)
    safeguard_pattern = re.compile(r"\b(not|cannot|does not|did not|without|no)\b", re.I)
    for sentence in sentence_split:
        if risk_pattern.search(sentence) and not safeguard_pattern.search(sentence):
            risky.append(compact(sentence)[:300])
    add("reporting.causal_language", not risky, "No unqualified causal-mediation or mechanism-confirmation wording was detected.", {"flagged": risky[:10]})

    author_names = ["Zhenghao Lu", "Yan Zhao", "Chenting Li", "Yang Peng", "Yunshi Peng", "Yao Qin", "欧阳小司", "秦yyyyy"]
    privacy_findings = []
    for doc in [main_doc, supp_doc]:
        combined = doc["text"] + " " + doc["package_text"]
        if args.require_anonymous:
            for name in author_names:
                if name.casefold() in combined.casefold():
                    privacy_findings.append(f"{Path(doc['path']).name}: author identifier {name}")
        path_markers = [
            "/" + "Users" + "/",
            "Desktop" + "/" + "psy",
            "file" + ":" + "///",
            "HOPE_DIARY_FINAL_WORKBOOK",
        ]
        for pattern in path_markers:
            if re.search(pattern, combined, re.I):
                privacy_findings.append(f"{Path(doc['path']).name}: internal path marker {pattern}")
        if "word/comments.xml" in doc["names"]:
            privacy_findings.append(f"{Path(doc['path']).name}: comments.xml present")
        if re.search(r"<w:(ins|del|moveFrom|moveTo)\b", doc["package_text"]):
            privacy_findings.append(f"{Path(doc['path']).name}: tracked-change XML present")
        if doc["orphan_media"]:
            privacy_findings.append(
                f"{Path(doc['path']).name}: orphan media parts {doc['orphan_media']}"
            )
        if args.require_anonymous:
            for field, value in doc["core"].items():
                if value:
                    privacy_findings.append(f"{Path(doc['path']).name}: core metadata {field}={value}")
    privacy_detail = (
        "Anonymous files contain no author identifiers, local paths, comments, tracked changes, or identifying core metadata."
        if args.require_anonymous
        else "Files contain no local paths, comments, tracked changes, or orphan media; author and core-metadata checks were intentionally disabled for the full manuscript."
    )
    add("privacy.docx_package", not privacy_findings, privacy_detail, {"findings": privacy_findings})

    appendix_absent = "supplementary appendix a administered daily items and scoring" not in canonical(supp_doc["text"])
    restriction_note = "omitted from this public-safe supplement" in canonical(supp_doc["text"])
    add("privacy.publicsafe_supplement", appendix_absent and restriction_note, "The public-safe supplement omits exact administered item wording and documents the restriction.")

    failures = [check for check in checks if check["status"] == "FAIL"]
    report = {
        "generated_at_utc": datetime.now(timezone.utc).isoformat(),
        "main_document": portable_path(main_path),
        "supplement_document": portable_path(supp_path),
        "tables_root": portable_path(tables_root),
        "summary": {"passed": len(checks) - len(failures), "failed": len(failures)},
        "checks": checks,
    }

    report_json = args.report_json or rebuild / "output" / "validation" / "submission_consistency.json"
    report_md = args.report_md or rebuild / "output" / "validation" / "submission_consistency.md"
    report_json.parent.mkdir(parents=True, exist_ok=True)
    report_md.parent.mkdir(parents=True, exist_ok=True)
    report_json.write_text(json.dumps(report, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    lines = [
        "# Submission consistency check",
        "",
        f"- Passed: {report['summary']['passed']}",
        f"- Failed: {report['summary']['failed']}",
        f"- Main document: `{report['main_document']}`",
        f"- Supplement: `{report['supplement_document']}`",
        f"- Frozen tables: `{report['tables_root']}`",
        "",
        "## Checks",
        "",
    ]
    for check in checks:
        lines.append(f"- **{check['status']} — {check['id']}**: {check['detail']}")
        if check["evidence"].get("missing_examples"):
            lines.append(f"  - Missing examples: {check['evidence']['missing_examples']}")
        if check["evidence"].get("findings"):
            lines.append(f"  - Findings: {check['evidence']['findings']}")
    report_md.write_text("\n".join(lines) + "\n", encoding="utf-8")

    print(json.dumps(report["summary"], ensure_ascii=False))
    print(report_json)
    print(report_md)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
