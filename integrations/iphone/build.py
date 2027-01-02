#!/usr/bin/env python3
"""Builds and signs Save to Rill.shortcut. Run it on a Mac:

    python3 integrations/iphone/build.py

iPhones open only signed shortcuts, and a signed one can't be read or compared,
so this script is the shortcut's source. Signing sends the shortcut to Apple. It
holds no address or token: the iPhone asks for both when someone adds it.
"""

import plistlib
import subprocess
import tempfile
from pathlib import Path

ACTION = "is.workflow.actions."
HERE = Path(__file__).resolve().parent


def output(step):
    """What an earlier step gave, by the name that the Shortcuts app shows."""
    return {"Type": "ActionOutput", "OutputUUID": step["UUID"], "OutputName": step["name"]}


SHARED = {"Type": "ExtensionInput"}


def variable(source):
    return {"Value": source, "WFSerializationType": "WFTextTokenAttachment"}


def text(*parts):
    """Text with variables in it. Each one stands where a U+FFFC is."""
    string, places = "", {}
    for part in parts:
        if isinstance(part, str):
            string += part
        else:
            places[f"{{{len(string)}, 1}}"] = part
            string += "\ufffc"
    return {
        "Value": {"string": string, "attachmentsByRange": places},
        "WFSerializationType": "WFTextTokenString",
    }


def dictionary(**items):
    return {
        "Value": {
            "WFDictionaryFieldValueItems": [
                {"WFItemType": 0, "WFKey": text(key), "WFValue": value}
                for key, value in items.items()
            ]
        },
        "WFSerializationType": "WFDictionaryFieldValue",
    }


steps = []


def step(action, name, **parameters):
    number = len(steps) + 1
    made = {"UUID": f"5A7E0000-0000-4000-8000-{number:012d}", "name": name}
    steps.append(
        {
            "WFWorkflowActionIdentifier": ACTION + action,
            "WFWorkflowActionParameters": {"UUID": made["UUID"], **parameters},
        }
    )
    return made


address = step("gettext", "Text", WFTextActionText="https://")
token = step("gettext", "Text", WFTextActionText="")


def without(pattern, source):
    return step(
        "text.replace",
        "Updated Text",
        WFInput=text(output(source)),
        WFReplaceTextFind=pattern,
        WFReplaceTextReplace="",
        WFReplaceTextRegularExpression=True,
    )


# Pasting can bring spaces along. The address also loses a last slash or an open
# story.
rill = without(r"^\s+|/*([?#].*)?\s*$", address)
secret = without(r"\s+", token)
title = step("getitemname", "Name", WFInput=variable(SHARED))
links = step("detect.link", "URLs", WFInput=variable(SHARED))
link = step("getitemfromlist", "Item from List", WFInput=variable(output(links)))
answer = step(
    "downloadurl",
    "Contents of URL",
    WFURL=text(output(rill), "/api/v1/links"),
    WFHTTPMethod="POST",
    WFHTTPHeaders=dictionary(Authorization=text("Bearer ", output(secret))),
    WFHTTPBodyType="JSON",
    WFJSONValues=dictionary(url=text(output(link)), title=text(output(title))),
    ShowHeaders=True,
)
# Rill answers with one of these, ready to read.
said = [
    step(
        "getvalueforkey",
        "Dictionary Value",
        WFInput=variable(output(answer)),
        WFDictionaryKey=key,
    )
    for key in ("message", "error")
]
step(
    "notification",
    "Notification",
    WFNotificationActionTitle="Save to Rill",
    WFNotificationActionBody=text(*map(output, said)),
    WFNotificationActionSound=False,
)


def question(index, words, default=""):
    return {
        "ActionIndex": index,
        "Category": "Parameter",
        "ParameterKey": "WFTextActionText",
        "Text": words,
        "DefaultValue": default,
    }


shortcut = {
    "WFWorkflowName": "Save to Rill",
    "WFWorkflowActions": steps,
    "WFWorkflowImportQuestions": [
        question(0, "What address do you open Rill at on this iPhone?", "https://"),
        question(1, "What is Rill's capture token?"),
    ],
    # Shows in the share sheet for pages and links, and for text with a link in it.
    "WFWorkflowTypes": ["ActionExtension"],
    "WFQuickActionSurfaces": [],
    "WFWorkflowInputContentItemClasses": [
        "WFURLContentItem",
        "WFSafariWebPageContentItem",
        "WFArticleContentItem",
        "WFRichTextContentItem",
        "WFStringContentItem",
    ],
    "WFWorkflowOutputContentItemClasses": [],
    "WFWorkflowHasShortcutInputVariables": True,
    # Teal, with the symbol that Shortcuts gives a new shortcut.
    "WFWorkflowIcon": {
        "WFWorkflowIconGlyphNumber": 59511,
        "WFWorkflowIconStartColor": 431817727,
    },
    "WFWorkflowMinimumClientVersion": 900,
    "WFWorkflowMinimumClientVersionString": "900",
    "WFWorkflowClientVersion": "2605.0.5",
}

if __name__ == "__main__":
    # An iPhone names the shortcut after its file.
    target = HERE / "Save to Rill.shortcut"
    with tempfile.TemporaryDirectory() as folder:
        plain, signed = Path(folder, "plain.shortcut"), Path(folder, "signed.shortcut")
        plain.write_bytes(plistlib.dumps(shortcut, fmt=plistlib.FMT_BINARY))
        command = ["shortcuts", "sign", "--mode", "anyone", "--input", plain, "--output", signed]
        # The tool sometimes says that a file doesn't exist when it does.
        for _ in range(5):
            if subprocess.run(command).returncode == 0 and signed.exists():
                break
        else:
            raise SystemExit("macOS couldn't sign the shortcut. Try again.")
        target.write_bytes(signed.read_bytes())
    print(f"Signed {target.name}")
