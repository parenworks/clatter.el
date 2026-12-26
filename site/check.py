"""Exercise the simulated buffers and bouncer with no IRC connection."""
import re
import shutil
import sys

from playwright.sync_api import expect, sync_playwright


with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path=shutil.which("chromium"))
    for width in (1440, 1024, 820, 390, 320):
        errors = []
        page = browser.new_page(viewport={"width": width, "height": 900})
        page.on("pageerror", lambda e: errors.append(str(e)))
        page.on("response", lambda r: errors.append(r.url) if r.status >= 400 else None)
        page.goto(sys.argv[1])
        page.evaluate("document.fonts.ready")
        page.evaluate("Promise.all([...document.querySelectorAll('img[src]')].map(i => {i.loading='eager';return i.decode()}))")
        for repo in ("CLatter", "clatter-irc", "clatter.el", "clatter-clim"):
            anchor = page.locator("#family").get_by_role("link", name=re.compile("^" + re.escape(repo) + " "))
            anchor.click()
            project = page.locator(anchor.get_attribute("href"))
            expect(project.locator("h2")).to_have_text(repo)
            expect(project).to_be_in_viewport()
            expect(project.locator(".resources a").first).to_have_attribute(
                "href", "https://github.com/parenworks/" + repo)
            details = project.locator("details")
            if details.get_attribute("open") is None:
                details.locator("summary").click()
            expect(details.locator("pre")).to_be_visible()
            assert page.evaluate("document.documentElement.scrollWidth <= innerWidth")
        page.locator("#terminal .capture").click()
        viewer = page.get_by_role("dialog")
        expect(viewer.locator("img")).to_have_attribute("src", re.compile(r"/terminal\.webp$"))
        viewer.get_by_role("button", name="clatter.el").click()
        expect(viewer.locator("img")).to_have_attribute("src", re.compile(r"/emacs\.png$"))
        page.keyboard.press("Escape")
        expect(viewer).not_to_be_visible()
        page.locator("#terminal .compare").click()
        expect(viewer.locator("img")).to_have_attribute("src", re.compile(r"/emacs\.png$"))
        viewer.get_by_role("button", name="Close").click()
        expect(viewer).not_to_be_visible()
        page.get_by_text("Try a session", exact=False).click()
        page.wait_for_load_state("networkidle")
        page.on("request", lambda r: errors.append(r.url))
        page.context.set_offline(True)
        msg = page.locator("#message")
        log = page.locator("#lines")
        msg.fill("draft for channel")
        page.locator('[data-name="ada"]').click()
        expect(msg).to_have_value("")
        msg.fill("only in the private buffer")
        msg.press("Enter")
        expect(log).to_contain_text("only in the private buffer")
        msg.fill("/join #clatter")
        msg.press("Enter")
        expect(msg).to_have_value("draft for channel")
        expect(log).not_to_contain_text("only in the private buffer")
        page.locator("#toggle").click()
        expect(msg).to_be_disabled()
        for _ in range(4):
            page.locator("#queue").click()
        expect(page.locator("#queue")).to_be_disabled()
        expect(log).not_to_contain_text("New build")
        page.locator("#toggle").click()
        expect(log.locator(".replay")).to_have_count(3)
        expect(msg).to_have_value("draft for channel")
        expect(page.locator('[data-name="ada"]')).to_have_text("ada (1)")
        msg.fill("/query ada")
        msg.press("Enter")
        expect(log.locator(".replay")).to_have_count(1)
        expect(log).to_contain_text("saved a seat")
        expect(log).not_to_contain_text("New build")
        page.locator('[data-name="#lisp"]').click()
        expect(log).to_contain_text("REPL is ready")
        assert page.evaluate("document.documentElement.scrollWidth <= innerWidth")
        page.locator("#reset").click()
        expect(log.locator(".replay")).to_have_count(0)
        expect(page.locator("#connection")).to_have_text("Connected")
        assert not errors, errors
        page.close()
        print("PASS", width)
    browser.close()
