import re


def region_for_location(location: str) -> str:
    return re.sub(r"(?<=[0-9])-[a-z]\Z", "", location)
