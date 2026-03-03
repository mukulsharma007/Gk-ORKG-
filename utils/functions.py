import json
import shortuuid
import os

metadata_file = "utils/metadata.json"
shortuuid.set_alphabet("0123456789abcdefghijklmnopqrstuvwxyz")

def _read():
    with open(metadata_file) as file:
        metadata = json.load(file)
    return metadata

def _write(metadata):
    with open(metadata_file, "w") as file:
        file.write(json.dumps(metadata, indent=4))

def get_mapped_name(name):
    metadata = _read()
    if name in metadata["file_mapping"].keys():
        return metadata["file_mapping"][name]["mapped_name"]
    metadata["file_mapping"][name] = {}
    filename, extension = os.path.splitext(name)
    mapped_name = shortuuid.uuid()[:8] + extension
    metadata["file_mapping"][name]["mapped_name"] = mapped_name
    _write(metadata)
    return mapped_name

def get_resource_url(name):
    metadata = _read()
    if "resource_url" in metadata["file_mapping"][name]:
        return metadata["file_mapping"][name]["resource_url"]
    return "https://www.example.com/resource"