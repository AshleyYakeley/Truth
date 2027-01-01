from .domain import PinaforeDomain


def setup(app):
    app.add_domain(PinaforeDomain)
    return {"parallel_read_safe": True, "parallel_write_safe": True}
