#!/usr/bin/env python3
"""Send the download report as one mail with a plain-text and an HTML part.

The caller has already checked that mail is configured. A mail server that
is down is still not a reason to fail a run whose real work succeeded, so
the shell step keeps this script's exit code as a warning.
"""

from __future__ import annotations

import os
import smtplib
from email.message import EmailMessage

host = os.environ["SMTP_HOST"]
port = int(os.environ.get("SMTP_PORT") or 587)
user = os.environ.get("SMTP_USER", "")
recipient = os.environ["NOTIFY_TO"]

message = EmailMessage()
message["Subject"] = os.environ["SUBJECT"]
message["From"] = user or "ci@localhost"
message["To"] = recipient
message.set_content(os.environ["TEXT"])
message.add_alternative(os.environ["HTML"], subtype="html")

if port == 465:
    client = smtplib.SMTP_SSL(host, port, timeout=30)
else:
    client = smtplib.SMTP(host, port, timeout=30)
    client.starttls()
with client:
    if user:
        client.login(user, os.environ.get("SMTP_PASS", ""))
    client.send_message(message)

print("downloads: mail handed to the SMTP server")
