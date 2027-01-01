"""Render pinadoc JSON as Sphinx declarations and cross-references."""

import json
import re
from collections import Counter
from pathlib import Path

from docutils import nodes
from sphinx import addnodes
from sphinx.domains import Domain, ObjType
from sphinx.roles import XRefRole
from sphinx.util.docutils import SphinxDirective
from sphinx.util.nodes import make_id, make_refnode


def anchor_name(names):
    # Prefer a qualified name for overloaded operators such as ==.Entity.
    name = max(names, key=len)
    return re.sub(r"[^a-zA-Z0-9_.]", lambda match: f"-{ord(match[0]):x}-", name)


def signature_parts(item):
    """Yield literal text, declared names and references in display order."""
    kind = item["kind"]
    if kind == "subtype":
        yield "subtype "
        yield from item["subtype"]
        yield " <: "
        yield from item["supertype"]
        return

    if kind == "type":
        yield "type storable " if item["storable"] else "type "
        params = item["parameters"]
        if item["infix"] and params:
            yield from params[0]
            yield " "
            params = params[1:]

    for index, name in enumerate(item["names"]):
        if index:
            yield ", "
        yield {"name": name}

    if kind == "type":
        for param in params:
            yield " "
            yield from param
        if item["equivalent"] is not None:
            yield " = "
            yield from item["equivalent"]
        if item["from"] is not None:
            yield " (from "
            yield from item["from"]
            yield ")"
    elif "type" in item:
        yield " : "
        yield from item["type"]
        if item.get("optional"):
            yield " [optional]"


class AutoModule(SphinxDirective):
    required_arguments = 1
    final_argument_whitespace = True

    def run(self):
        _, path = self.env.relfn2path(self.arguments[0])
        self.env.note_dependency(path)
        try:
            data = json.loads(Path(path).read_text(encoding="utf-8"))
            self.module = data["module"]
            self.domain = self.env.get_domain("pinafore")
            return self.render(data["items"])
        except (OSError, ValueError, KeyError, TypeError) as error:
            raise self.error(f"Cannot read pinadoc JSON {path}: {error}") from error

    def render(self, items, parent=None):
        result = []
        for item in items:
            kind = item["kind"]
            if kind == "heading":
                title, messages = self.parse_inline(item["title"])
                node = nodes.section()
                node += nodes.title("", "", *title)
                node["ids"] = [make_id(self.env, self.state.document, "", node[0].astext())]
                self.state.document.note_implicit_target(node)
                node.extend(messages)
                content = node
            else:
                node = addnodes.desc(domain="pinafore", objtype=kind, classes=["pinafore", kind])
                sig = addnodes.desc_signature()
                for part in signature_parts(item):
                    if isinstance(part, str):
                        sig += nodes.Text(part)
                    elif "name" in part:
                        sig += addnodes.desc_name("", part["name"])
                    else:
                        ref = addnodes.pending_xref(
                            refdomain="pinafore", reftype="type", reftarget=part["ref"],
                            refwarn=False, **{"pinafore:module": self.module},
                        )
                        ref += nodes.Text(part["ref"])
                        sig += ref
                names = item.get("names", [])
                if kind == "field" and parent:
                    names = [f"{name}.{parent}" for name in names]
                if names:
                    anchor = make_id(self.env, self.state.document, f"pinafore-{kind}", anchor_name(names))
                    sig["ids"] = [anchor]
                    self.state.document.note_explicit_target(sig)
                    entries = []
                    for name in names:
                        self.domain.note_object(self.module, kind, name, anchor)
                        entries.append(("single", f"{name} ({kind}, {self.module})", anchor, "", None))
                    result.append(addnodes.index(entries=entries))
                    parent = names[0]
                node += sig
                content = addnodes.desc_content()
                node += content
            content.extend(self.parse_text_to_nodes(item["description"]))
            content.extend(self.render(item["children"], parent))
            result.append(node)
        return result


class PinaforeDomain(Domain):
    name = "pinafore"
    label = "Pinafore"
    object_types = {
        kind: ObjType(kind, kind, "obj")
        for kind in ("type", "value", "pattern", "field", "constructor")
    }
    directives = {"automodule": AutoModule}
    roles = {kind: XRefRole() for kind in (*object_types, "obj")}
    initial_data = {"objects": {}}

    def note_object(self, module, kind, name, anchor):
        self.data["objects"].setdefault(name, []).append((module, kind, self.env.docname, anchor))

    def clear_doc(self, docname):
        objects = self.data["objects"]
        for name, entries in list(objects.items()):
            remaining = [entry for entry in entries if entry[2] != docname]
            if remaining:
                objects[name] = remaining
            else:
                del objects[name]

    def merge_domaindata(self, docnames, otherdata):
        for name, entries in otherdata["objects"].items():
            for entry in entries:
                if entry[2] in docnames:
                    self.data["objects"].setdefault(name, []).append(entry)

    def get_objects(self):
        for name, entries in self.data["objects"].items():
            counts = Counter(entry[:2] for entry in entries)
            for module, kind, docname, anchor in entries:
                if counts[module, kind] == 1:
                    yield f"{module}::{name}", name, kind, docname, anchor, 1

    def resolve_xref(self, env, fromdocname, builder, typ, target, node, contnode):
        module, _, name = target.rpartition("::")
        if not module:
            name = target
        entries = [
            entry for entry in self.data["objects"].get(name, [])
            if (typ == "obj" or typ == entry[1]) and (not module or module == entry[0])
        ]
        if not module:
            for preferred in (node.get("pinafore:module"), "pinafore"):
                matches = [entry for entry in entries if entry[0] == preferred]
                if matches:
                    entries = matches
                    break
        if len(entries) == 1:
            module, _, docname, anchor = entries[0]
            return make_refnode(builder, fromdocname, docname, anchor, contnode, f"{module}::{name}")
        return None

    def resolve_any_xref(self, env, fromdocname, builder, target, node, contnode):
        ref = self.resolve_xref(env, fromdocname, builder, "obj", target, node, contnode)
        return [("pinafore:obj", ref)] if ref is not None else []
