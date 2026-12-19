# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
# -*- coding: utf-8 -*-

"""
    OpenGEODE - ASN.1 File Editor extension
    Provides syntax highlighting, line numbers, autocompletion, LSP diagnostics,
    and a toggleable Vim mode for ASN.1 files.
    (c) 2026 Maxime Perrotin & ESA - European Space Agency

    Ported from opengeode/opengeode/asn1_editor.py (OpenGEODE, ESA) for the
    ASN.1/ACN ICD Studio. Changes for this host application:
      * host integration goes through editor.vim_status_callback /
        editor.vim_command_callback / status_callback instead of duck-typing the
        OpenGEODE main window (which also held RTEMS/SDL state);
      * ASN1Highlighter accepts a palette so it works in the light theme;
      * default monospace font resolved from the platform;
      * asn1scc LSP server discovery (find_lsp_server) and ACN language id;
      * small fixes: the completer is optional, no crash without Qt window.

"""

import os
import json
import shutil
import subprocess
import threading
import urllib.parse
from pathlib import Path
from PySide6.QtWidgets import QPlainTextEdit, QCompleter, QWidget, QTextEdit, QLineEdit
from PySide6.QtGui import QSyntaxHighlighter, QTextCharFormat, QColor, QFont, QTextCursor, QKeyEvent, QPainter, QTextFormat, QTextDocument, QPalette
from PySide6.QtCore import Qt, QRegularExpression, QStringListModel, QRect, QSize, QObject, Signal

class ASN1Highlighter(QSyntaxHighlighter):
    """ASN.1 syntax highlighting (keywords, type references, strings, comments).

    ``palette`` lets the host switch between the dark and light editor themes;
    the defaults reproduce the original OpenGEODE colours.
    """

    #: Accepted extra keywords (ACN vocabulary) in addition to ASN.1 ones.
    # Dark: no blue keywords (pure #0000FF has only ~2:1 contrast on the dark
    # editor surface).  Amber keywords reach ~10:1, teal type names ~11.8:1,
    # muted grey comments and rose strings stay distinct without competing.
    DARK_PALETTE = {
        "keyword": "#FBBF24", "type": "#5EEAD4", "comment": "#8B9BB4",
        "string": "#F9A8D4",
    }
    # Light: unchanged dark-on-light colours (all comfortably above 4.5:1).
    LIGHT_PALETTE = {
        "keyword": "#B45309", "type": "#0F766E", "comment": "#64748B",
        "string": "#B91C1C",
    }
    KEYWORDS = [
        "DEFINITIONS", "BEGIN", "END", "IMPORTS", "EXPORTS",
        "FROM", "CHOICE", "SEQUENCE", "OF", "INTEGER", "SET",
        "BOOLEAN", "OCTET", "STRING", "REAL", "ENUMERATED", "BIT",
        "SIZE", "WITH", "COMPONENTS", "CONSTRAINED", "BY",
        "TRUE", "FALSE", "MIN", "MAX", "OPTIONAL", "DEFAULT",
        "IA5String", "NumericString", "VisibleString", "UTF8String",
        "UTCTime", "GeneralizedTime", "OBJECT", "IDENTIFIER",
        "APPLICATION", "UNIVERSAL", "PRIVATE", "NULL",
    ]
    #: ACN keywords; only highlighted when the instance is told it is ACN.
    ACN_KEYWORDS = [
        "encoding", "size", "null-terminated", "present-when", "determinant",
        "mapping-function", "post-encoding", "pre-decoding", "post-decoding",
        "save-position", "termination-pattern", "encode-values", "fixed",
        "true-value", "false-value", "Int", "Bool", "String", "external",
        "alignToNext", "pad-pattern", "endianness",
    ]

    def __init__(self, parent=None, palette=None, language="asn1"):
        super().__init__(parent)
        self.language = str(language).lower()
        self.palette = dict(palette or self.DARK_PALETTE)
        self.highlighting_rules = []
        # Compile once: highlighting runs per visible block on every repaint.
        self._compiled = []
        c = self.palette

        keyword_format = QTextCharFormat()
        keyword_format.setForeground(QColor(c["keyword"]))
        keyword_format.setFontWeight(QFont.Weight.Bold)
        words = self.KEYWORDS + (self.ACN_KEYWORDS if self.language == "acn" else [])
        self.highlighting_rules.append((
            r"\b(" + "|".join(words) + r")\b", keyword_format
        ))

        # Types (Uppercase identifiers): bold and teal
        type_format = QTextCharFormat()
        type_format.setForeground(QColor(c["type"]))
        type_format.setFontWeight(QFont.Weight.Bold)
        self.highlighting_rules.append((
            r"\b[A-Z][a-zA-Z0-9_-]*\b", type_format
        ))

        # Comments (-- to end of line or another --): italic and green
        comment_format = QTextCharFormat()
        comment_format.setForeground(QColor(c["comment"]))
        comment_format.setFontItalic(True)
        self.highlighting_rules.append((
            r"--[^\n]*", comment_format
        ))

        # Strings: dark red
        string_format = QTextCharFormat()
        string_format.setForeground(QColor(c["string"]))
        self.highlighting_rules.append((r'"[^"\n]*"', string_format))
        self.highlighting_rules.append((r"'[0-9A-Fa-f]+'H", string_format))
        self.highlighting_rules.append((r"'[01]+'B", string_format))

        for pattern, fmt in self.highlighting_rules:
            self._compiled.append((QRegularExpression(pattern), fmt))

    def set_palette(self, palette):
        """Switch colours in place, then repaint (used by the theme toggle)."""
        self.palette = dict(palette)
        self.__init_colours__()
        self.rehighlight()

    def __init_colours__(self):
        c = self.palette
        self._compiled[0][1].setForeground(QColor(c["keyword"]))
        self._compiled[1][1].setForeground(QColor(c["type"]))
        self._compiled[2][1].setForeground(QColor(c["comment"]))
        for _regex, fmt in self._compiled[3:]:
            fmt.setForeground(QColor(c["string"]))

    def highlightBlock(self, text):
        for expression, fmt in self._compiled:
            match_iterator = expression.globalMatch(text)
            while match_iterator.hasNext():
                match = match_iterator.next()
                self.setFormat(match.capturedStart(), match.capturedLength(), fmt)


class LineNumberArea(QWidget):
    def __init__(self, editor):
        super().__init__(editor)
        self.codeEditor = editor

    def sizeHint(self):
        return QSize(self.codeEditor.lineNumberAreaWidth(), 0)

    def paintEvent(self, event):
        self.codeEditor.lineNumberAreaPaintEvent(event)


class VimLineEdit(QLineEdit):
    """':'-command / '/' search line of the Vim bar.

    ``target`` is the ASN1TextEdit the command applies to; the host supplies
    it when creating the bar (no reaching into the main window).
    """

    def __init__(self, parent=None):
        super().__init__(parent)
        self.history = []
        self.pointer = 0
        self.target = None
        # Host hook: called for a ':' command after Enter (the pane dispatches
        # :apply, :validate, :<line>...). '/' searches stay in the editor.
        self.on_command = None

    def keyPressEvent(self, e):
        if e.key() == Qt.Key_Escape:
            self.clear()
            self.pointer = len(self.history)
            if self.parentWidget():
                self.parentWidget().hide()
            if self.target is not None:
                self.target.setFocus()
                self.target.set_vim_state("NORMAL")
            e.accept()
            return
        elif e.key() == Qt.Key_Return:
            text = self.text()
            if text and (not self.history or self.history[-1] != text):
                self.history.append(text)
            self.pointer = len(self.history)
            if callable(self.on_command) and not text.startswith(("%s", "s")):
                self.on_command()
                e.accept()
                return
            
            if text.startswith("%s") or text.startswith("s"):
                if self.target is not None:
                    self.target.process_vim_substitution(text)
                    self.clear()
                    if self.parentWidget():
                        self.parentWidget().hide()
                    self.target.setFocus()
                    self.target.set_vim_state("NORMAL")
                e.accept()
                return
                
            QLineEdit.keyPressEvent(self, e)
            return
        elif e.key() == Qt.Key_Up:
            if self.text() and self.text() not in self.history:
                self.history.insert(self.pointer + 1, self.text())
            self.pointer = max(0, self.pointer - 1)
            try:
                self.setText(self.history[self.pointer])
            except IndexError:
                pass
            return
        elif e.key() == Qt.Key_Down:
            self.pointer = min(len(self.history), self.pointer + 1)
            try:
                self.setText(self.history[self.pointer])
            except IndexError:
                self.clear()
            return

        QLineEdit.keyPressEvent(self, e)


class ASN1TextEdit(QPlainTextEdit):
    def __init__(self, parent=None):
        super().__init__(parent)
        self._completer = None
        self.error_lines = set()
        self.error_messages = {}
        # Surface colours for current-line/error highlights; set_theme() swaps them.
        self.colors = {
            "current_line": "#EAF2FB", "error_line": "#FFCCCC",
            "gutter_bg": "#F0F4F9", "gutter_text": "#6B7A90",
            "text": "#1F2937",
        }
        
        # Vim mode properties
        self.vim_mode_enabled = False
        self.vim_state = "NORMAL" # NORMAL, INSERT, VISUAL, VISUAL_BLOCK, PENDING
        self.vim_pending_key = None
        self.yank_buffer = ""
        self.yank_is_line = False
        self.visual_anchor_cursor = None
        self.indent_size = 3
        self.last_search_pattern = ""
        self.vim_count = ""
        self.vim_pending_count = ""
        self.last_edit_action = None
        self.vim_insert_trigger = ""
        self.is_recording_insert = False
        self.last_insert_text = ""
        self.insert_start_pos = 0
        self.is_macro_edit_block_open = False

        # Host hooks (ICD Studio provides these; OpenGEODE used to reach into
        # its own main window from here, which couples the editor to the host).
        #   vim_status_callback(state)        -- NORMAL / INSERT / VISUAL / ...
        #   vim_command_callback(prefix)      -- ':' or '/' opens the host bar
        #   status_callback(message)          -- transient status text
        self.vim_status_callback = None
        self.vim_command_callback = None
        self.status_callback = None
        
        self.setFont(QFont('UbuntuMono', 12))
        self.setLineWrapMode(QPlainTextEdit.NoWrap)
        
        # Line number area setup
        self.lineNumberArea = LineNumberArea(self)
        
        self.blockCountChanged.connect(self.updateLineNumberAreaWidth)
        self.updateRequest.connect(self.updateLineNumberArea)
        self.cursorPositionChanged.connect(self.highlightCurrentLineAndErrors)
        
        self.updateLineNumberAreaWidth(0)
        self.highlightCurrentLineAndErrors()

    def set_theme(self, dark):
        """Match the host theme (extra-selection colours and gutter)."""
        self.colors = dict(
            {
                "current_line": "#132A45", "error_line": "#4A1D24",
                "gutter_bg": "#0F1621", "gutter_text": "#7D8CA3",
                "text": "#E6EDF7",
            } if dark else {
                "current_line": "#EAF2FB", "error_line": "#FFD9D9",
                "gutter_bg": "#F0F4F9", "gutter_text": "#6B7A90",
                "text": "#1F2937",
            }
        )
        self.highlightCurrentLineAndErrors()
        if hasattr(self, "lineNumberArea"):
            self.lineNumberArea.update()

    def setCompleter(self, completer):
        if self._completer:
            self._completer.activated.disconnect()
            
        self._completer = completer
        if not self._completer:
            return
            
        self._completer.setWidget(self)
        self._completer.setCompletionMode(QCompleter.PopupCompletion)
        self._completer.setCaseSensitivity(Qt.CaseInsensitive)
        self._completer.activated.connect(self.insertCompletion)

    def notify(self, message):
        """Show a transient message through the host's status callback."""
        if callable(self.status_callback):
            self.status_callback(message)

    def process_vim_substitution(self, cmd):
        if not (cmd.startswith("%s") or cmd.startswith("s")):
            return
            
        cmd_type = "%s" if cmd.startswith("%s") else "s"
        separator_idx = len(cmd_type)
        if len(cmd) <= separator_idx:
            return
            
        separator = cmd[separator_idx]
        if separator not in ('/', ',', '#', '@'):
            return
            
        parts = cmd.split(separator)
        if len(parts) >= 3:
            old_val = parts[1]
            new_val = parts[2]
            flags = parts[3] if len(parts) > 3 else ""
            
            cursor = self.textCursor()
            cursor.beginEditBlock()
            
            is_global_lines = (cmd_type == "%s")
            is_global_inline = 'g' in flags
            
            import re
            try:
                pattern = re.compile(old_val)
                count = 0
                
                start_line = 0 if is_global_lines else cursor.blockNumber()
                end_line = self.document().blockCount() - 1 if is_global_lines else cursor.blockNumber()
                
                for line_num in range(end_line, start_line - 1, -1):
                    block = self.document().findBlockByNumber(line_num)
                    if not block.isValid(): continue
                    line_text = block.text()
                    
                    matches = list(pattern.finditer(line_text))
                    if not matches: continue
                    
                    if not is_global_inline:
                        matches = [matches[0]]
                        
                    for match in reversed(matches):
                        start, end = match.span()
                        replacement = match.expand(new_val.replace('\\n', '\n'))
                        
                        c = QTextCursor(block)
                        c.setPosition(block.position() + start)
                        c.setPosition(block.position() + end, QTextCursor.KeepAnchor)
                        c.insertText(replacement)
                        count += 1
                        
                cursor.endEditBlock()
                self.notify(f"Substituted {count} occurrence(s).")
            except Exception as e:
                cursor.endEditBlock()
                self.notify(f"Substitution error: {e}")
        else:
            self.notify("Invalid substitution syntax.")

    def completer(self):
        return self._completer

    def insertCompletion(self, completion):
        if self._completer.widget() is not self:
            return
        tc = self.textCursor()
        extra = len(completion) - len(self._completer.completionPrefix())
        tc.movePosition(QTextCursor.Left)
        tc.movePosition(QTextCursor.EndOfWord)
        tc.insertText(completion[-extra:])
        self.setTextCursor(tc)

    def textUnderCursor(self):
        tc = self.textCursor()
        tc.select(QTextCursor.WordUnderCursor)
        return tc.selectedText()

    def focusInEvent(self, e):
        if self._completer:
            self._completer.setWidget(self)
        super().focusInEvent(e)

    def event(self, e):
        from PySide6.QtCore import QEvent
        if e.type() == QEvent.ShortcutOverride:
            if e.modifiers() == Qt.ControlModifier and e.key() == Qt.Key_N:
                e.accept()
                return True
        return super().event(e)

    def keyPressEvent(self, e: QKeyEvent):
        # 1. If completer popup is visible, handle selection override first
        if self._completer and self._completer.popup().isVisible():
            if e.modifiers() == Qt.ControlModifier and e.key() == Qt.Key_N:
                popup = self._completer.popup()
                current_row = popup.currentIndex().row()
                next_row = (current_row + 1) % popup.model().rowCount()
                popup.setCurrentIndex(popup.model().index(next_row, 0))
                e.accept()
                return
            if e.key() == Qt.Key_Escape:
                if self.vim_mode_enabled:
                    self.set_vim_state("NORMAL")
                self._completer.popup().hide()
                e.accept()
                return
            if e.key() in (Qt.Key_Enter, Qt.Key_Return, Qt.Key_Tab, Qt.Key_Backtab):
                e.ignore()
                return

        if self.isReadOnly() and self.vim_mode_enabled and self.vim_state != "NORMAL":
            self.set_vim_state("NORMAL")

        # 2. If Vim mode is enabled and we are not in INSERT mode, handle keys via Vim emulation
        if self.vim_mode_enabled and self.vim_state != "INSERT":
            # Handle Ctrl-V for VISUAL_BLOCK mode
            if e.modifiers() == Qt.ControlModifier and e.key() == Qt.Key_V:
                if self.vim_state == "VISUAL_BLOCK":
                    # Toggle back to NORMAL mode
                    self.set_vim_state("NORMAL")
                else:
                    self.set_vim_state("VISUAL_BLOCK")
                    self.visual_anchor_cursor = self.textCursor()
                    # Clear normal selection
                    cursor = self.textCursor()
                    cursor.clearSelection()
                    self.setTextCursor(cursor)
                e.accept()
                return

            # Handle REPLACE state
            if self.vim_state == "REPLACE":
                if e.key() == Qt.Key_Escape:
                    self.set_vim_state("NORMAL")
                    e.accept()
                    return
                char = e.text()
                if char and len(char) == 1 and char not in ("\r", "\n"):
                    has_count = bool(self.vim_count)
                    count = int(self.vim_count) if has_count else 1
                    self.vim_count = ""
                    
                    cursor = self.textCursor()
                    cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, count)
                    cursor.insertText(char * count)
                    self.setTextCursor(cursor)
                    
                    self.last_edit_action = { 'type': 'r', 'char': char, 'count': count }
                    self.set_vim_state("NORMAL")
                    e.accept()
                    return
                # Ignore non-character control keys in replace mode
                return

            key = e.key()
            
            # Universal Escape to Normal Mode
            if key == Qt.Key_Escape:
                cursor = self.textCursor()
                cursor.clearSelection()
                self.setTextCursor(cursor)
                self.set_vim_state("NORMAL")
                e.accept()
                return
                
            # Allow arrow keys to navigate even in NORMAL/VISUAL mode
            if key in (Qt.Key_Left, Qt.Key_Right, Qt.Key_Up, Qt.Key_Down):
                if self.vim_state in ("VISUAL", "VISUAL_BLOCK"):
                    self.handle_visual_mode_key(e)
                else:
                    self.handle_normal_mode_key(e)
                e.accept()
                return
                
            if self.vim_state in ("VISUAL", "VISUAL_BLOCK"):
                self.handle_visual_mode_key(e)
            elif self.vim_state == "PENDING":
                self.handle_pending_mode_key(e)
            else:
                self.handle_normal_mode_key(e)
            e.accept()
            return

        # 3. Escape from INSERT mode back to NORMAL mode
        if self.vim_mode_enabled and self.vim_state == "INSERT" and e.key() == Qt.Key_Escape:
            self.set_vim_state("NORMAL")
            e.accept()
            return

        # Auto-dedent on typing closing brackets/parentheses
        if not self.vim_mode_enabled or self.vim_state == "INSERT":
            if e.text() in ('}', ')', ']'):
                cursor = self.textCursor()
                block = cursor.block()
                line_text = block.text()
                col = cursor.positionInBlock()
                prefix = line_text[:col]
                if prefix.strip() == "":
                    dedent_size = min(len(prefix), self.indent_size)
                    if dedent_size > 0:
                        cursor.movePosition(QTextCursor.Left, QTextCursor.KeepAnchor, dedent_size)
                        cursor.removeSelectedText()
                        cursor.insertText(e.text())
                        self.setTextCursor(cursor)
                        e.accept()
                        return

        # Auto-indent on pressing Enter/Return
        if not self.vim_mode_enabled or self.vim_state == "INSERT":
            if e.key() in (Qt.Key_Return, Qt.Key_Enter):
                self.perform_auto_indent()
                e.accept()
                return



        if e.key() == Qt.Key_Tab:
            self.insertPlainText(" " * self.indent_size)
            return

        isShortcut = ((e.modifiers() & Qt.ControlModifier) and e.key() in (Qt.Key_E, Qt.Key_N))
        if not self._completer or not isShortcut:
            super().keyPressEvent(e)

        if self.vim_mode_enabled and self.vim_state == "INSERT" and not isShortcut:
            if self._completer and not self._completer.popup().isVisible():
                self._completer.popup().hide()
                return

        ctrlOrShift = e.modifiers() & (Qt.ControlModifier | Qt.ShiftModifier)
        if not self._completer or (ctrlOrShift and e.text() == "" and not isShortcut):
            return

        eow = "~!@#$%^&*()_+{}|:\"<>?,./;'[]\\-="
        hasModifier = (e.modifiers() != Qt.NoModifier) and not ctrlOrShift
        
        # Dynamically harvest buffer words and update completer model
        self.update_completer_words()
        
        completionPrefix = self.textUnderCursor()

        if not isShortcut and (hasModifier or e.text() == "" or len(completionPrefix) < 2 or e.text()[-1] in eow):
            self._completer.popup().hide()
            return

        if completionPrefix != self._completer.completionPrefix():
            self._completer.setCompletionPrefix(completionPrefix)
            self._completer.popup().setCurrentIndex(self._completer.completionModel().index(0, 0))

        # Only display the autocompletion box when there is an actual match to autocomplete
        if not isShortcut:
            count = self._completer.completionCount()
            if count == 0:
                self._completer.popup().hide()
                return
            elif count == 1 and self._completer.currentCompletion().lower() == completionPrefix.lower():
                self._completer.popup().hide()
                return

        cr = self.cursorRect()
        cr.setWidth(self._completer.popup().sizeHintForColumn(0) + self._completer.popup().verticalScrollBar().sizeHint().width())
        self._completer.complete(cr)

    def inputMethodEvent(self, event):
        if self.vim_mode_enabled and self.vim_state != "INSERT":
            commit_text = event.commitString()
            if commit_text:
                for char in commit_text:
                    from PySide6.QtGui import QKeyEvent
                    from PySide6.QtCore import QEvent
                    key_evt = QKeyEvent(QEvent.KeyPress, 0, Qt.NoModifier, char)
                    self.keyPressEvent(key_evt)
            event.accept()
            return
        super().inputMethodEvent(event)

    # Vim Mode State Machine
    def set_vim_state(self, state):
        if self.vim_state == "INSERT" and state == "NORMAL":
            self.exit_insert_mode()
            
        self.vim_state = state
        if state in ("NORMAL", "INSERT"):
            self.vim_pending_key = None
            self.vim_count = ""
            self.vim_pending_count = ""
            
        if state == "INSERT":
            self.insert_start_pos = self.textCursor().position()
            self.is_recording_insert = True
            self.last_insert_text = ""
            
        if callable(self.vim_status_callback):
            self.vim_status_callback(state)

    def exit_insert_mode(self):
        if self.is_recording_insert:
            self.is_recording_insert = False
            start = min(self.insert_start_pos, self.textCursor().position())
            end = max(self.insert_start_pos, self.textCursor().position())
            cursor = self.textCursor()
            cursor.setPosition(start)
            cursor.setPosition(end, QTextCursor.KeepAnchor)
            self.last_insert_text = cursor.selectedText()
            self.last_insert_text = self.last_insert_text.replace("\u2029", "\n")
            
            if self.vim_insert_trigger == 'cw':
                self.last_edit_action = {
                    'type': 'cw',
                    'count': 1,
                    'text': self.last_insert_text
                }
            elif self.vim_insert_trigger in ('c_block', 'I_block', 'A_block') and hasattr(self, 'visual_block_insert_lines'):
                rect = self.visual_block_insert_lines
                start_line, end_line, start_col, end_col = rect
                if start_line != end_line and self.last_insert_text:
                    doc = self.document()
                    cursor.beginEditBlock()
                    for line in range(start_line + 1, end_line + 1):
                        block = doc.findBlockByNumber(line)
                        if block.isValid():
                            block_len = max(0, block.length() - 1)
                            if self.vim_insert_trigger == 'A_block':
                                insert_col = min(end_col + 1, block_len)
                            else:
                                insert_col = min(start_col, block_len)
                            
                            cursor.setPosition(block.position() + insert_col)
                            cursor.insertText(self.last_insert_text)
                    cursor.endEditBlock()
                    
                self.last_edit_action = {
                    'type': 'insert',
                    'trigger': self.vim_insert_trigger,
                    'text': self.last_insert_text
                }
            else:
                self.last_edit_action = {
                    'type': 'insert',
                    'trigger': self.vim_insert_trigger,
                    'text': self.last_insert_text
                }
                
            if getattr(self, 'is_macro_edit_block_open', False):
                self.textCursor().endEditBlock()
                self.is_macro_edit_block_open = False

    def handle_normal_mode_key(self, e):
        text = e.text()
        key = e.key()
        
        # Ignore modifier keys alone
        if key in (Qt.Key_Control, Qt.Key_Shift, Qt.Key_Alt, Qt.Key_Meta, Qt.Key_AltGr, Qt.Key_CapsLock):
            return
            
        # Check if key is a digit for count prefix
        if text.isdigit():
            if text == '0' and not self.vim_count:
                # '0' without a count prefix is a movement command (start of line)
                cursor = self.textCursor()
                cursor.movePosition(QTextCursor.StartOfLine)
                self.setTextCursor(cursor)
                return
            else:
                self.vim_count += text
                return
                
        # Non-digit: consume the accumulated count prefix
        has_count = bool(self.vim_count)
        count = int(self.vim_count) if has_count else 1
        
        # We only clear self.vim_count here if this is NOT a pending trigger
        # (since pending commands like "d", "y" need the count inside PENDING state)
        if text not in ('d', 'y', 'g', 'c', 'f', '<', '>', 'r'):
            self.vim_count = ""
            
        # Check Ctrl-R for Redo
        if e.modifiers() == Qt.ControlModifier and key == Qt.Key_R:
            self.vim_count = ""
            for _ in range(count):
                self.redo()
            return

        # Movements
        if text == 'h' or key == Qt.Key_Left:
            for _ in range(count):
                self.moveCursor(QTextCursor.Left)
        elif text == 'j' or key == Qt.Key_Down:
            for _ in range(count):
                self.moveCursor(QTextCursor.Down)
        elif text == 'k' or key == Qt.Key_Up:
            for _ in range(count):
                self.moveCursor(QTextCursor.Up)
        elif text == 'l' or key == Qt.Key_Right:
            for _ in range(count):
                self.moveCursor(QTextCursor.Right)
        elif text == '^':
            cursor = self.textCursor()
            block_text = cursor.block().text()
            spaces = len(block_text) - len(block_text.lstrip())
            cursor.movePosition(QTextCursor.StartOfLine)
            cursor.movePosition(QTextCursor.Right, QTextCursor.MoveAnchor, spaces)
            self.setTextCursor(cursor)
        elif text == '$' or key == Qt.Key_End:
            self.moveCursor(QTextCursor.EndOfLine)
        elif key == Qt.Key_Home:
            self.moveCursor(QTextCursor.StartOfLine)
        elif text == '{':
            self.vim_paragraph_backward(count=count, keep_anchor=False)
        elif text == '}':
            self.vim_paragraph_forward(count=count, keep_anchor=False)
        elif text == '(':
            self.vim_sentence_backward(count=count, keep_anchor=False)
        elif text == ')':
            self.vim_sentence_forward(count=count, keep_anchor=False)
            
        # Entering other modes
        elif text == 'i':
            self.vim_insert_trigger = 'i'
            self.set_vim_state("INSERT")
        elif text == 'a':
            self.vim_insert_trigger = 'a'
            self.moveCursor(QTextCursor.Right)
            self.set_vim_state("INSERT")
        elif text == 'o':
            self.vim_insert_trigger = 'o'
            cursor = self.textCursor()
            indent = self.get_indentation_for_new_line(cursor.block())
            cursor.movePosition(QTextCursor.EndOfLine)
            for _ in range(count):
                cursor.insertText("\n" + indent)
            self.setTextCursor(cursor)
            self.set_vim_state("INSERT")
        elif text == 'O':
            self.vim_insert_trigger = 'O'
            cursor = self.textCursor()
            indent = self.get_indentation_for_new_line(cursor.block())
            cursor.movePosition(QTextCursor.StartOfLine)
            for _ in range(count):
                cursor.insertText(indent + "\n")
            cursor.movePosition(QTextCursor.Up)
            self.setTextCursor(cursor)
            self.set_vim_state("INSERT")
        elif text == 'v':
            self.set_vim_state("VISUAL")
            # Store visual anchor cursor
            self.visual_anchor_cursor = self.textCursor()
            
        # Commands
        elif text == 'u':
            for _ in range(count):
                self.undo()
        elif text == 'p':
            for _ in range(count):
                self.vim_paste()
        elif text == 'x':
            cursor = self.textCursor()
            cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, count)
            self.yank_buffer = cursor.selectedText()
            self.yank_is_line = False
            cursor.removeSelectedText()
            self.setTextCursor(cursor)
            self.last_edit_action = { 'type': 'x', 'count': count }
        elif text == '.':
            if self.last_edit_action:
                action = self.last_edit_action
                repeat_count = count if has_count else action.get('count', 1)
                
                if action['type'] == 'insert':
                    trigger = action.get('trigger', 'i')
                    insert_text = action.get('text', '')
                    if trigger == 'i':
                        cursor = self.textCursor()
                        for _ in range(repeat_count):
                            cursor.insertText(insert_text)
                        self.setTextCursor(cursor)
                    elif trigger == 'a':
                        self.moveCursor(QTextCursor.Right)
                        cursor = self.textCursor()
                        for _ in range(repeat_count):
                            cursor.insertText(insert_text)
                        self.setTextCursor(cursor)
                    elif trigger == 'o':
                        cursor = self.textCursor()
                        indent = self.get_indentation_for_new_line(cursor.block())
                        cursor.movePosition(QTextCursor.EndOfLine)
                        for _ in range(repeat_count):
                            cursor.insertText("\n" + indent + insert_text)
                        self.setTextCursor(cursor)
                    elif trigger == 'O':
                        cursor = self.textCursor()
                        indent = self.get_indentation_for_new_line(cursor.block())
                        cursor.movePosition(QTextCursor.StartOfLine)
                        for _ in range(repeat_count):
                            cursor.insertText(indent + insert_text + "\n")
                        cursor.movePosition(QTextCursor.Up)
                        self.setTextCursor(cursor)
                elif action['type'] == 'dd':
                    self.vim_delete_line(count=repeat_count)
                elif action['type'] == 'dw':
                    self.vim_delete_word(count=repeat_count)
                elif action['type'] == 'cw':
                    self.vim_delete_word(count=repeat_count)
                    cursor = self.textCursor()
                    cursor.insertText(action.get('text', ''))
                    self.setTextCursor(cursor)
                elif action['type'] in ('df', 'dt'):
                    self.vim_delete_to_char(action['char'], include_char=(action['type'] == 'df'), count=repeat_count)
                elif action['type'] == 'x':
                    cursor = self.textCursor()
                    cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, repeat_count)
                    cursor.removeSelectedText()
                    self.setTextCursor(cursor)
                elif action['type'] == 'r':
                    cursor = self.textCursor()
                    cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, repeat_count)
                    cursor.insertText(action['char'] * repeat_count)
                    self.setTextCursor(cursor)
                elif action['type'] == '<':
                    self.vim_shift_left(count=repeat_count)
                elif action['type'] == '>':
                    self.vim_shift_right(count=repeat_count)
                elif action['type'] == 'case':
                    if action['target'] == 'line':
                        self.vim_change_case_lines(action['mode'], count=repeat_count)
                    elif action['target'] == 'word':
                        self.vim_change_case_words(action['mode'], count=repeat_count)
                elif action['type'] == '~':
                    self.vim_toggle_case(count=repeat_count)
        elif text == 'G':
            if has_count:
                cursor = self.textCursor()
                target_block = max(0, count - 1)
                target_block = min(target_block, self.document().blockCount() - 1)
                block = self.document().findBlockByNumber(target_block)
                cursor.setPosition(block.position())
                self.setTextCursor(cursor)
            else:
                self.moveCursor(QTextCursor.End)
        elif text == 'n':
            for _ in range(count):
                self.search_forward(self.last_search_pattern)
        elif text == 'N':
            for _ in range(count):
                self.search_backward(self.last_search_pattern)
        elif text == '*':
            word = self.textUnderCursor()
            if word:
                self.last_search_pattern = word
                self.search_forward(word)
                for _ in range(count - 1):
                    self.search_forward(word)
        elif text == '#':
            word = self.textUnderCursor()
            if word:
                self.last_search_pattern = word
                self.search_backward(word)
                for _ in range(count - 1):
                    self.search_backward(word)
            
        # Pending triggers: d, y, g, c, f, <, >
        elif text in ('d', 'y', 'g', 'c', 'f', '<', '>'):
            self.vim_pending_key = text
            self.set_vim_state("PENDING")
        elif text == 'r':
            self.set_vim_state("REPLACE")
        elif text == '~':
            self.vim_toggle_case(count=count)
            self.last_edit_action = { 'type': '~', 'count': count }
            
        # Command line mode triggers
        elif text == ':':
            if callable(self.vim_command_callback):
                self.vim_command_callback(":")
        elif text == '/':
            if callable(self.vim_command_callback):
                self.vim_command_callback("/")

    def setPlainText(self, text):
        super().setPlainText(text)
        self.indent_size = self.detect_indent_size()

    def detect_indent_size(self):
        text = self.toPlainText()
        lines = text.splitlines()
        space_counts = []
        for line in lines:
            stripped = line.lstrip()
            if not stripped:
                continue
            count = len(line) - len(stripped)
            if count > 0:
                space_counts.append(count)
        if not space_counts:
            return 3
        diffs = []
        for i in range(1, len(space_counts)):
            d = abs(space_counts[i] - space_counts[i-1])
            if d > 0 and d <= 8:
                diffs.append(d)
        if diffs:
            from collections import Counter
            most_common = Counter(diffs).most_common(1)
            if most_common:
                return most_common[0][0]
        from collections import Counter
        most_common = Counter(space_counts).most_common(1)
        if most_common:
            val = most_common[0][0]
            for c in (4, 3, 2, 8):
                if val % c == 0:
                    return c
            return val
        return 3

    def get_indentation_for_new_line(self, block):
        line_text = block.text()
        leading_spaces_count = len(line_text) - len(line_text.lstrip(' '))
        indent = " " * leading_spaces_count
        stripped_line = line_text.strip()
        if stripped_line and stripped_line[-1] in ('{', '(', '['):
            indent += " " * self.indent_size
        return indent

    def perform_auto_indent(self):
        cursor = self.textCursor()
        block = cursor.block()
        line_text = block.text()
        col = cursor.positionInBlock()
        
        prefix = line_text[:col]
        suffix = line_text[col:]
        
        leading_spaces_count = len(prefix) - len(prefix.lstrip(' '))
        indent = " " * leading_spaces_count
        
        stripped_prefix = prefix.strip()
        increase_indent = False
        if stripped_prefix and stripped_prefix[-1] in ('{', '(', '['):
            increase_indent = True
            
        if increase_indent:
            indent += " " * self.indent_size
            
        stripped_suffix = suffix.strip()
        if increase_indent and stripped_suffix and stripped_suffix[0] in ('}', ')', ']'):
            cursor.insertText("\n" + indent + "\n" + (" " * leading_spaces_count))
            cursor.movePosition(QTextCursor.Up)
            cursor.movePosition(QTextCursor.EndOfLine)
            self.setTextCursor(cursor)
            return
            
        cursor.insertText("\n" + indent)
        self.setTextCursor(cursor)

    def update_completer_words(self):
        if not self._completer:
            return
        model = self._completer.model()
        existing_words = []
        if model:
            if hasattr(model, 'stringList'):
                existing_words = list(model.stringList())
            else:
                for r in range(model.rowCount()):
                    existing_words.append(model.data(model.index(r, 0)))
        import re
        content = self.toPlainText()
        buffer_words = re.findall(r'\b[a-zA-Z_][a-zA-Z0-9_-]*\b', content)
        all_words = sorted(list(set(existing_words + buffer_words)))
        if model and hasattr(model, 'setStringList'):
            model.setStringList(all_words)
        else:
            new_model = QStringListModel(all_words, self._completer)
            self._completer.setModel(new_model)

    def search_forward(self, pattern):
        if not pattern:
            return
        cursor = self.document().find(pattern, self.textCursor())
        if not cursor.isNull():
            self.setTextCursor(cursor)
        else:
            cursor = self.document().find(pattern, 0)
            if not cursor.isNull():
                self.setTextCursor(cursor)
            else:
                self.notify(f"Pattern not found: {pattern}")

    def search_backward(self, pattern):
        if not pattern:
            return
        cursor = self.document().find(pattern, self.textCursor(), QTextDocument.FindBackward)
        if not cursor.isNull():
            self.setTextCursor(cursor)
        else:
            end_cursor = self.textCursor()
            end_cursor.movePosition(QTextCursor.End)
            cursor = self.document().find(pattern, end_cursor, QTextDocument.FindBackward)
            if not cursor.isNull():
                self.setTextCursor(cursor)
            else:
                self.notify(f"Pattern not found: {pattern}")

    def handle_pending_mode_key(self, e):
        text = e.text()
        key = e.key()
        
        # Ignore modifier keys alone
        if key in (Qt.Key_Control, Qt.Key_Shift, Qt.Key_Alt, Qt.Key_Meta, Qt.Key_AltGr, Qt.Key_CapsLock):
            return
            
        # Accumulate count if digit is typed in pending state
        if text.isdigit():
            self.vim_pending_count += text
            self.set_vim_state("PENDING")
            return
            
        first = self.vim_pending_key
        
        # If first is 'd' and user presses 'f' or 't', wait for target char
        if first == 'd' and text in ('f', 't'):
            self.vim_pending_key = 'd' + text
            self.set_vim_state("PENDING")
            return
            
        # If first is 'g' and user presses 'u' or 'U', wait for target char/motion
        if first == 'g' and text in ('u', 'U'):
            self.vim_pending_key = 'g' + text
            self.set_vim_state("PENDING")
            return
            
        # Combine counts
        count = 1
        if self.vim_count:
            count *= int(self.vim_count)
        if self.vim_pending_count:
            count *= int(self.vim_pending_count)
            
        self.set_vim_state("NORMAL") # Reset by default
        
        if first == 'd' and text == 'd':
            self.vim_delete_line(count=count)
            self.last_edit_action = { 'type': 'dd', 'count': count }
        elif first == 'd' and text == 'w':
            self.vim_delete_word(count=count)
            self.last_edit_action = { 'type': 'dw', 'count': count }
        elif first == 'y' and text == 'y':
            self.vim_yank_line(count=count)
        elif first == 'g' and text == 'g':
            cursor = self.textCursor()
            target_block = max(0, count - 1)
            target_block = min(target_block, self.document().blockCount() - 1)
            block = self.document().findBlockByNumber(target_block)
            cursor.setPosition(block.position())
            self.setTextCursor(cursor)
        elif first == 'c' and text == 'w':
            self.vim_insert_trigger = 'cw'
            self.vim_delete_word(count=count)
            self.set_vim_state("INSERT")
        elif first == 'f' and len(text) == 1:
            self.vim_find_char(text, count=count)
        elif (first == 'df' or first == 'dt') and len(text) == 1:
            self.vim_delete_to_char(text, include_char=(first == 'df'), count=count)
            self.last_edit_action = { 'type': first, 'char': text, 'count': count }
        elif first == '<' and text == '<':
            self.vim_shift_left(count=count)
            self.last_edit_action = { 'type': '<', 'count': count }
        elif first == '>' and text == '>':
            self.vim_shift_right(count=count)
            self.last_edit_action = { 'type': '>', 'count': count }
        elif first in ('gu', 'gU'):
            if text == first[-1:]:
                self.vim_change_case_lines(mode=first, count=count)
                self.last_edit_action = { 'type': 'case', 'mode': first, 'target': 'line', 'count': count }
            elif text == 'w':
                self.vim_change_case_words(mode=first, count=count)
                self.last_edit_action = { 'type': 'case', 'mode': first, 'target': 'word', 'count': count }

    def handle_visual_mode_key(self, e):
        text = e.text()
        key = e.key()
        cursor = self.textCursor()
        
        is_block = (self.vim_state == "VISUAL_BLOCK")
        
        # In visual block mode, we don't keep anchor in the standard text cursor
        move_anchor = QTextCursor.MoveAnchor if is_block else QTextCursor.KeepAnchor
        
        # Handle visual pending 'g' key
        if self.vim_pending_key == 'g':
            self.vim_pending_key = None
            if text == 'u':
                if is_block:
                    self.vim_change_case_visual_block('lower')
                elif cursor.hasSelection():
                    selected_text = cursor.selectedText()
                    cursor.insertText(selected_text.lower())
                self.set_vim_state("NORMAL")
                self.setTextCursor(cursor)
                return
            elif text == 'U':
                if is_block:
                    self.vim_change_case_visual_block('upper')
                elif cursor.hasSelection():
                    selected_text = cursor.selectedText()
                    cursor.insertText(selected_text.upper())
                self.set_vim_state("NORMAL")
                self.setTextCursor(cursor)
                return

        if text == 'g':
            self.vim_pending_key = 'g'
            return
            
        if text == 'h' or key == Qt.Key_Left:
            cursor.movePosition(QTextCursor.Left, move_anchor)
        elif text == 'j' or key == Qt.Key_Down:
            cursor.movePosition(QTextCursor.Down, move_anchor)
        elif text == 'k' or key == Qt.Key_Up:
            cursor.movePosition(QTextCursor.Up, move_anchor)
        elif text == 'l' or key == Qt.Key_Right:
            cursor.movePosition(QTextCursor.Right, move_anchor)
        elif text == '0' or key == Qt.Key_Home:
            cursor.movePosition(QTextCursor.StartOfLine, move_anchor)
        elif text == '^':
            block_text = cursor.block().text()
            spaces = len(block_text) - len(block_text.lstrip())
            cursor.movePosition(QTextCursor.StartOfLine, move_anchor)
            cursor.movePosition(QTextCursor.Right, move_anchor, spaces)
        elif text == '$' or key == Qt.Key_End:
            cursor.movePosition(QTextCursor.EndOfLine, move_anchor)
        elif text == 'G':
            cursor.movePosition(QTextCursor.End, move_anchor)
        elif text == '{':
            self.vim_paragraph_backward(count=1, keep_anchor=not is_block)
            return
        elif text == '}':
            self.vim_paragraph_forward(count=1, keep_anchor=not is_block)
            return
        elif text == '(':
            self.vim_sentence_backward(count=1, keep_anchor=not is_block)
            return
        elif text == ')':
            self.vim_sentence_forward(count=1, keep_anchor=not is_block)
            return
            
        # Editing commands in Visual Mode
        elif text == 'v':
            if is_block:
                self.set_vim_state("VISUAL")
                # Convert block selection to normal selection
                pos = cursor.position()
                cursor.setPosition(self.visual_anchor_cursor.position())
                cursor.setPosition(pos, QTextCursor.KeepAnchor)
                self.setTextCursor(cursor)
            else:
                self.set_vim_state("NORMAL")
                cursor.clearSelection()
                self.setTextCursor(cursor)
            return
        elif text == 'd' or text == 'x':
            if is_block:
                self.vim_delete_visual_block()
            elif cursor.hasSelection():
                self.yank_buffer = cursor.selectedText()
                self.yank_is_line = False
                cursor.removeSelectedText()
            self.set_vim_state("NORMAL")
            return
        elif text == 'y':
            if is_block:
                self.vim_yank_visual_block()
            elif cursor.hasSelection():
                self.yank_buffer = cursor.selectedText()
                self.yank_is_line = False
            cursor.clearSelection()
            self.set_vim_state("NORMAL")
            return
        elif text == 'c':
            if is_block:
                cursor.beginEditBlock()
                self.is_macro_edit_block_open = True
                rect = self.get_visual_block_rect()
                if rect:
                    self.visual_block_insert_lines = rect
                self.vim_delete_visual_block()
                self.vim_insert_trigger = 'c_block'
            elif cursor.hasSelection():
                cursor.beginEditBlock()
                self.is_macro_edit_block_open = True
                self.yank_buffer = cursor.selectedText()
                self.yank_is_line = False
                cursor.removeSelectedText()
                self.vim_insert_trigger = 'c'
            else:
                self.vim_insert_trigger = 'c'
            self.set_vim_state("INSERT")
            return
        elif text == 'u':
            if is_block:
                self.vim_change_case_visual_block('lower')
            elif cursor.hasSelection():
                selected_text = cursor.selectedText()
                cursor.insertText(selected_text.lower())
            self.set_vim_state("NORMAL")
            return
        elif text == 'U':
            if is_block:
                self.vim_change_case_visual_block('upper')
            elif cursor.hasSelection():
                selected_text = cursor.selectedText()
                cursor.insertText(selected_text.upper())
            self.set_vim_state("NORMAL")
            return
        elif text == '~':
            if is_block:
                self.vim_change_case_visual_block('toggle')
            elif cursor.hasSelection():
                selected_text = cursor.selectedText()
                toggled_chars = []
                for char in selected_text:
                    if char.islower():
                        toggled_chars.append(char.upper())
                    elif char.isupper():
                        toggled_chars.append(char.lower())
                    else:
                        toggled_chars.append(char)
                cursor.insertText("".join(toggled_chars))
            self.set_vim_state("NORMAL")
            return
        elif text == 'i':
            cursor.clearSelection()
            self.setTextCursor(cursor)
            self.vim_insert_trigger = 'i'
            self.set_vim_state("INSERT")
            return
        elif text == 'I' and is_block:
            cursor.beginEditBlock()
            self.is_macro_edit_block_open = True
            rect = self.get_visual_block_rect()
            if rect: self.visual_block_insert_lines = rect
            self.vim_insert_trigger = 'I_block'
            start_line, end_line, start_col, end_col = rect
            doc = self.document()
            top_block = doc.findBlockByNumber(start_line)
            top_col = min(start_col, max(0, top_block.length() - 1))
            cursor.setPosition(top_block.position() + top_col)
            self.setTextCursor(cursor)
            self.set_vim_state("INSERT")
            return
        elif text == 'A' and is_block:
            cursor.beginEditBlock()
            self.is_macro_edit_block_open = True
            rect = self.get_visual_block_rect()
            if rect: self.visual_block_insert_lines = rect
            self.vim_insert_trigger = 'A_block'
            start_line, end_line, start_col, end_col = rect
            doc = self.document()
            top_block = doc.findBlockByNumber(start_line)
            top_col = min(end_col + 1, max(0, top_block.length() - 1))
            cursor.setPosition(top_block.position() + top_col)
            self.setTextCursor(cursor)
            self.set_vim_state("INSERT")
            return
        elif text in ('>', '<'):
            start_block = -1
            end_block = -1
            if is_block:
                rect = self.get_visual_block_rect()
                if rect:
                    start_block = rect[0]
                    end_block = rect[1]
            elif cursor.hasSelection():
                start = cursor.selectionStart()
                end = cursor.selectionEnd()
                start_block = self.document().findBlock(start).blockNumber()
                end_block = self.document().findBlock(end).blockNumber()
                
            if start_block != -1 and end_block != -1:
                cursor.beginEditBlock()
                for i in range(start_block, end_block + 1):
                    block = self.document().findBlockByNumber(i)
                    if not block.isValid():
                        continue
                    if text == '>':
                        cursor.setPosition(block.position())
                        cursor.insertText(" " * self.indent_size)
                    else:  # '<'
                        block_text = block.text()
                        leading_spaces = len(block_text) - len(block_text.lstrip(' '))
                        to_remove = min(leading_spaces, self.indent_size)
                        if to_remove > 0:
                            cursor.setPosition(block.position())
                            cursor.setPosition(block.position() + to_remove, QTextCursor.KeepAnchor)
                            cursor.removeSelectedText()
                cursor.endEditBlock()
            return
            
        self.setTextCursor(cursor)

    # Vim Operations
    def get_visual_block_rect(self):
        """ Returns (start_line, end_line, start_col, end_col) for the current visual block. """
        if not self.visual_anchor_cursor:
            return None
        anchor_pos = self.visual_anchor_cursor.position()
        current_pos = self.textCursor().position()
        
        doc = self.document()
        anchor_block = doc.findBlock(anchor_pos)
        current_block = doc.findBlock(current_pos)
        
        start_line = min(anchor_block.blockNumber(), current_block.blockNumber())
        end_line = max(anchor_block.blockNumber(), current_block.blockNumber())
        
        anchor_col = anchor_pos - anchor_block.position()
        current_col = current_pos - current_block.position()
        
        start_col = min(anchor_col, current_col)
        end_col = max(anchor_col, current_col)
        
        return start_line, end_line, start_col, end_col

    def vim_delete_visual_block(self):
        """ Deletes the text within the visual block and saves it to the yank buffer. """
        rect = self.get_visual_block_rect()
        if not rect: return
        start_line, end_line, start_col, end_col = rect
        
        doc = self.document()
        cursor = self.textCursor()
        cursor.beginEditBlock()
        
        yank_text = []
        for line in range(start_line, end_line + 1):
            block = doc.findBlockByNumber(line)
            if block.isValid():
                block_len = max(0, block.length() - 1)
                s_col = min(start_col, block_len)
                e_col = min(end_col + 1, block_len)
                if s_col < e_col:
                    cursor.setPosition(block.position() + s_col)
                    cursor.setPosition(block.position() + e_col, QTextCursor.KeepAnchor)
                    yank_text.append(cursor.selectedText())
                    cursor.removeSelectedText()
                else:
                    yank_text.append("")
                    
        cursor.endEditBlock()
        self.yank_buffer = "\n".join(yank_text)
        self.yank_is_line = False
        
        # move cursor to top-left of the block
        top_block = doc.findBlockByNumber(start_line)
        top_col = min(start_col, max(0, top_block.length() - 1))
        cursor.setPosition(top_block.position() + top_col)
        self.setTextCursor(cursor)

    def vim_yank_visual_block(self):
        """ Yanks the text within the visual block into the yank buffer. """
        rect = self.get_visual_block_rect()
        if not rect: return
        start_line, end_line, start_col, end_col = rect
        
        doc = self.document()
        yank_text = []
        for line in range(start_line, end_line + 1):
            block = doc.findBlockByNumber(line)
            if block.isValid():
                block_len = max(0, block.length() - 1)
                s_col = min(start_col, block_len)
                e_col = min(end_col + 1, block_len)
                if s_col < e_col:
                    c = QTextCursor(block)
                    c.setPosition(block.position() + s_col)
                    c.setPosition(block.position() + e_col, QTextCursor.KeepAnchor)
                    yank_text.append(c.selectedText())
                else:
                    yank_text.append("")
                    
        self.yank_buffer = "\n".join(yank_text)
        self.yank_is_line = False
        
        # move cursor to top-left of the block
        top_block = doc.findBlockByNumber(start_line)
        top_col = min(start_col, max(0, top_block.length() - 1))
        cursor = self.textCursor()
        cursor.setPosition(top_block.position() + top_col)
        self.setTextCursor(cursor)

    def vim_change_case_visual_block(self, mode):
        """ Changes the case of the text within the visual block. mode can be 'lower', 'upper', or 'toggle'. """
        rect = self.get_visual_block_rect()
        if not rect: return
        start_line, end_line, start_col, end_col = rect
        
        doc = self.document()
        cursor = self.textCursor()
        cursor.beginEditBlock()
        
        for line in range(start_line, end_line + 1):
            block = doc.findBlockByNumber(line)
            if block.isValid():
                block_len = max(0, block.length() - 1)
                s_col = min(start_col, block_len)
                e_col = min(end_col + 1, block_len)
                if s_col < e_col:
                    cursor.setPosition(block.position() + s_col)
                    cursor.setPosition(block.position() + e_col, QTextCursor.KeepAnchor)
                    text = cursor.selectedText()
                    if mode == 'lower':
                        new_text = text.lower()
                    elif mode == 'upper':
                        new_text = text.upper()
                    else: # toggle
                        toggled_chars = []
                        for char in text:
                            if char.islower(): toggled_chars.append(char.upper())
                            elif char.isupper(): toggled_chars.append(char.lower())
                            else: toggled_chars.append(char)
                        new_text = "".join(toggled_chars)
                    cursor.insertText(new_text)
                    
        cursor.endEditBlock()
        
        # move cursor to top-left of the block
        top_block = doc.findBlockByNumber(start_line)
        top_col = min(start_col, max(0, top_block.length() - 1))
        cursor.setPosition(top_block.position() + top_col)
        self.setTextCursor(cursor)

    def vim_delete_line(self, count=1):
        cursor = self.textCursor()
        cursor.movePosition(QTextCursor.StartOfLine)
        for _ in range(count):
            cursor.movePosition(QTextCursor.Down, QTextCursor.KeepAnchor)
        if not cursor.hasSelection():
            cursor.movePosition(QTextCursor.EndOfLine, QTextCursor.KeepAnchor)
        self.yank_buffer = cursor.selectedText()
        self.yank_is_line = True
        cursor.removeSelectedText()
        self.setTextCursor(cursor)

    def vim_delete_to_char(self, char, include_char=True, count=1):
        cursor = self.textCursor()
        current_line = cursor.block().text()
        pos = cursor.positionInBlock()
        idx = pos
        for _ in range(count):
            idx = current_line.find(char, idx + 1)
            if idx == -1:
                break
        if idx != -1:
            target_pos = cursor.block().position() + idx
            if include_char:
                target_pos += 1
            cursor.setPosition(target_pos, QTextCursor.KeepAnchor)
            self.yank_buffer = cursor.selectedText()
            self.yank_is_line = False
            cursor.removeSelectedText()
            self.setTextCursor(cursor)

    def vim_delete_word(self, count=1):
        cursor = self.textCursor()
        for _ in range(count):
            cursor.movePosition(QTextCursor.EndOfWord, QTextCursor.KeepAnchor)
            while True:
                if not cursor.movePosition(QTextCursor.NextCharacter, QTextCursor.KeepAnchor):
                    break
                char = cursor.selectedText()[-1:]
                if char != " ":
                    cursor.movePosition(QTextCursor.PreviousCharacter, QTextCursor.KeepAnchor)
                    break
        self.yank_buffer = cursor.selectedText()
        self.yank_is_line = False
        cursor.removeSelectedText()
        self.setTextCursor(cursor)

    def vim_shift_left(self, count=1):
        cursor = self.textCursor()
        start_block = cursor.blockNumber()
        for i in range(count):
            block = self.document().findBlockByNumber(start_block + i)
            if not block.isValid():
                break
            text = block.text()
            leading_spaces = len(text) - len(text.lstrip(' '))
            spaces_to_remove = min(leading_spaces, self.indent_size)
            if spaces_to_remove > 0:
                block_cursor = QTextCursor(block)
                block_cursor.movePosition(QTextCursor.StartOfBlock)
                block_cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, spaces_to_remove)
                block_cursor.removeSelectedText()

    def vim_shift_right(self, count=1):
        cursor = self.textCursor()
        start_block = cursor.blockNumber()
        for i in range(count):
            block = self.document().findBlockByNumber(start_block + i)
            if not block.isValid():
                break
            block_cursor = QTextCursor(block)
            block_cursor.movePosition(QTextCursor.StartOfBlock)
            block_cursor.insertText(" " * self.indent_size)

    def vim_change_case_lines(self, mode, count=1):
        cursor = self.textCursor()
        start_block = cursor.blockNumber()
        for i in range(count):
            block = self.document().findBlockByNumber(start_block + i)
            if not block.isValid():
                break
            block_cursor = QTextCursor(block)
            block_cursor.movePosition(QTextCursor.StartOfBlock)
            block_cursor.movePosition(QTextCursor.EndOfBlock, QTextCursor.KeepAnchor)
            text = block_cursor.selectedText()
            new_text = text.lower() if mode == 'gu' else text.upper()
            block_cursor.insertText(new_text)

    def vim_change_case_words(self, mode, count=1):
        cursor = self.textCursor()
        for _ in range(count):
            cursor.movePosition(QTextCursor.NextWord, QTextCursor.KeepAnchor)
        text = cursor.selectedText()
        new_text = text.lower() if mode == 'gu' else text.upper()
        cursor.insertText(new_text)
        self.setTextCursor(cursor)

    def vim_toggle_case(self, count=1):
        cursor = self.textCursor()
        cursor.movePosition(QTextCursor.Right, QTextCursor.KeepAnchor, count)
        text = cursor.selectedText()
        toggled_chars = []
        for char in text:
            if char.islower():
                toggled_chars.append(char.upper())
            elif char.isupper():
                toggled_chars.append(char.lower())
            else:
                toggled_chars.append(char)
        toggled_text = "".join(toggled_chars)
        cursor.insertText(toggled_text)
        self.setTextCursor(cursor)

    def vim_paragraph_backward(self, count=1, keep_anchor=False):
        cursor = self.textCursor()
        move_anchor = QTextCursor.KeepAnchor if keep_anchor else QTextCursor.MoveAnchor
        for _ in range(count):
            cursor.movePosition(QTextCursor.Up, move_anchor)
            while cursor.block().text().strip() != "":
                if not cursor.movePosition(QTextCursor.Up, move_anchor):
                    break
        cursor.movePosition(QTextCursor.StartOfLine, move_anchor)
        self.setTextCursor(cursor)

    def vim_paragraph_forward(self, count=1, keep_anchor=False):
        cursor = self.textCursor()
        move_anchor = QTextCursor.KeepAnchor if keep_anchor else QTextCursor.MoveAnchor
        for _ in range(count):
            cursor.movePosition(QTextCursor.Down, move_anchor)
            while cursor.block().text().strip() != "":
                if not cursor.movePosition(QTextCursor.Down, move_anchor):
                    break
        cursor.movePosition(QTextCursor.StartOfLine, move_anchor)
        self.setTextCursor(cursor)

    def vim_sentence_backward(self, count=1, keep_anchor=False):
        cursor = self.textCursor()
        move_anchor = QTextCursor.KeepAnchor if keep_anchor else QTextCursor.MoveAnchor
        text = self.toPlainText()
        pos = cursor.position()
        for _ in range(count):
            start_idx = pos - 2
            j = pos - 1
            while j >= 0 and text[j] == ' ':
                j -= 1
            if j >= 0 and text[j] in ('.', '!', '?', '\n'):
                start_idx = j - 1
                
            found = False
            for i in range(start_idx, -1, -1):
                if i > 0 and text[i] == "\n" and text[i-1] == "\n":
                    pos = i + 1
                    found = True
                    break
                if text[i] in ('.', '!', '?') and i < len(text) - 1 and text[i+1] in (' ', '\n'):
                    pos = i + 1
                    while pos < len(text) - 1 and text[pos] == ' ':
                        pos += 1
                    found = True
                    break
            if not found:
                pos = 0
                break
        cursor.setPosition(pos, move_anchor)
        self.setTextCursor(cursor)

    def vim_sentence_forward(self, count=1, keep_anchor=False):
        cursor = self.textCursor()
        move_anchor = QTextCursor.KeepAnchor if keep_anchor else QTextCursor.MoveAnchor
        text = self.toPlainText()
        pos = cursor.position()
        for _ in range(count):
            found = False
            for i in range(pos + 1, len(text)):
                if i < len(text) - 1 and text[i] == "\n" and text[i+1] == "\n":
                    pos = i + 2
                    found = True
                    break
                if text[i] in ('.', '!', '?') and i < len(text) - 1 and text[i+1] in (' ', '\n'):
                    pos = i + 1
                    while pos < len(text) - 1 and text[pos] == ' ':
                        pos += 1
                    found = True
                    break
            if not found:
                pos = len(text)
                break
        cursor.setPosition(pos, move_anchor)
        self.setTextCursor(cursor)

    def vim_yank_line(self, count=1):
        original_cursor = self.textCursor()
        cursor = self.textCursor()
        cursor.movePosition(QTextCursor.StartOfLine)
        for _ in range(count):
            cursor.movePosition(QTextCursor.Down, QTextCursor.KeepAnchor)
        if not cursor.hasSelection() or cursor.block().blockNumber() == self.document().blockCount() - 1:
            cursor.movePosition(QTextCursor.EndOfLine, QTextCursor.KeepAnchor)
        self.yank_buffer = cursor.selectedText()
        if not self.yank_buffer.endswith("\n") and not self.yank_buffer.endswith("\u2029"):
            self.yank_buffer += "\n"
        self.yank_is_line = True
        self.setTextCursor(original_cursor)

    def vim_paste(self):
        if not self.yank_buffer:
            return
        cursor = self.textCursor()
        if self.yank_is_line:
            cursor.movePosition(QTextCursor.EndOfLine)
            cursor.insertText("\n" + self.yank_buffer.rstrip("\n"))
        else:
            cursor.insertText(self.yank_buffer)
        self.setTextCursor(cursor)

    def vim_find_char(self, char, count=1):
        cursor = self.textCursor()
        current_line = cursor.block().text()
        pos = cursor.positionInBlock()
        idx = pos
        for _ in range(count):
            idx = current_line.find(char, idx + 1)
            if idx == -1:
                break
        if idx != -1:
            cursor.setPosition(cursor.block().position() + idx)
            self.setTextCursor(cursor)

    # Line numbering helper methods
    def lineNumberAreaWidth(self):
        digits = 1
        max_blocks = max(1, self.blockCount())
        while max_blocks >= 10:
            max_blocks /= 10
            digits += 1
        space = 5 + self.fontMetrics().horizontalAdvance('9') * digits
        return space

    def updateLineNumberAreaWidth(self, _):
        self.setViewportMargins(self.lineNumberAreaWidth(), 0, 0, 0)

    def updateLineNumberArea(self, rect, dy):
        if dy:
            self.lineNumberArea.scroll(0, dy)
        else:
            self.lineNumberArea.update(0, rect.y(), self.lineNumberArea.width(), rect.height())
            
        if rect.contains(self.viewport().rect()):
            self.updateLineNumberAreaWidth(0)

    def resizeEvent(self, event):
        super().resizeEvent(event)
        cr = self.contentsRect()
        self.lineNumberArea.setGeometry(QRect(cr.left(), cr.top(), self.lineNumberAreaWidth(), cr.height()))

    def lineNumberAreaPaintEvent(self, event):
        painter = QPainter(self.lineNumberArea)
        painter.fillRect(event.rect(), QColor(self.colors.get("gutter_bg", "#F0F0F0")))

        block = self.firstVisibleBlock()
        blockNumber = block.blockNumber()
        top = int(self.blockBoundingGeometry(block).translated(self.contentOffset()).y())
        bottom = top + int(self.blockBoundingRect(block).height())

        while block.isValid() and top <= event.rect().bottom():
            if block.isVisible() and bottom >= event.rect().top():
                number = str(blockNumber + 1)
                has_error = blockNumber in self.error_lines
                painter.setPen(QColor("#E04A5F") if has_error
                               else QColor(self.colors.get("gutter_text", "#808080")))
                painter.drawText(0, top, self.lineNumberArea.width() - 5, self.fontMetrics().height(),
                                 Qt.AlignRight, number)

            block = block.next()
            top = bottom
            bottom = top + int(self.blockBoundingRect(block).height())
            blockNumber += 1

    def setErrorLines(self, lines, messages=None):
        ''' Set the 0-based block/line indices that should be highlighted as errors.

        ``messages`` optionally maps a line index to text shown in the gutter
        tooltip (local validation issues or LSP diagnostics). '''
        self.error_lines = set(lines)
        self.error_messages = dict(messages or {})
        self.highlightCurrentLineAndErrors()
        if hasattr(self, "lineNumberArea"):
            self.lineNumberArea.update()

    def highlightCurrentLineAndErrors(self):
        extraSelections = []
        
        # Add highlight for current line (only if not in VISUAL_BLOCK mode)
        if not self.isReadOnly() and getattr(self, 'vim_state', '') != "VISUAL_BLOCK":
            selection = QTextEdit.ExtraSelection()
            lineColor = QColor(self.colors.get("current_line", "#EAF2FB"))
            selection.format.setBackground(lineColor)
            selection.format.setProperty(QTextFormat.FullWidthSelection, True)
            selection.cursor = self.textCursor()
            selection.cursor.clearSelection()
            extraSelections.append(selection)

        # Add highlight for VISUAL_BLOCK mode
        if getattr(self, 'vim_mode_enabled', False) and getattr(self, 'vim_state', '') == "VISUAL_BLOCK" and getattr(self, 'visual_anchor_cursor', None):
            cursor = self.textCursor()
            anchor_pos = self.visual_anchor_cursor.position()
            current_pos = cursor.position()
            
            doc = self.document()
            anchor_block = doc.findBlock(anchor_pos)
            current_block = doc.findBlock(current_pos)
            
            anchor_line = anchor_block.blockNumber()
            current_line = current_block.blockNumber()
            
            anchor_col = anchor_pos - anchor_block.position()
            current_col = current_pos - current_block.position()
            
            start_line = min(anchor_line, current_line)
            end_line = max(anchor_line, current_line)
            
            start_col = min(anchor_col, current_col)
            end_col = max(anchor_col, current_col)
            
            selection_color = self.palette().color(QPalette.Highlight)
            text_color = self.palette().color(QPalette.HighlightedText)
            
            for line in range(start_line, end_line + 1):
                block = doc.findBlockByNumber(line)
                if block.isValid():
                    block_len = max(0, block.length() - 1)
                    s_col = min(start_col, block_len)
                    # Vim selects at least 1 character in visual block
                    e_col = min(end_col + 1, block_len) 
                    if s_col < e_col:
                        sel = QTextEdit.ExtraSelection()
                        sel.format.setBackground(selection_color)
                        sel.format.setForeground(text_color)
                        sel_cursor = QTextCursor(block)
                        sel_cursor.setPosition(block.position() + s_col)
                        sel_cursor.setPosition(block.position() + e_col, QTextCursor.KeepAnchor)
                        sel.cursor = sel_cursor
                        extraSelections.append(sel)
            
        # Add highlights for lines with errors
        doc = self.document()
        for line_num in self.error_lines:
            block = doc.findBlockByLineNumber(line_num)
            if block.isValid():
                selection = QTextEdit.ExtraSelection()
                selection.format.setBackground(QColor(self.colors.get("error_line", "#FFCCCC")))
                selection.format.setProperty(QTextFormat.FullWidthSelection, True)
                cursor = QTextCursor(block)
                selection.cursor = cursor
                extraSelections.append(selection)
                
        self.setExtraSelections(extraSelections)


# LSP Client Classes and Helpers
class LSPSignalEmitter(QObject):
    diagnostics_received = Signal(list) # Emits lists of dicts: {"line": int, "message": str}


class LSPReader(threading.Thread):
    def __init__(self, stream, signal_emitter):
        super().__init__()
        self.stream = stream
        self.signal_emitter = signal_emitter
        self.daemon = True
        self.running = True

    def run(self):
        buffer = b""
        while self.running:
            try:
                chunk = self.stream.read(1024)
                if not chunk:
                    break
                buffer += chunk
                while b"\r\n\r\n" in buffer:
                    parts = buffer.split(b"\r\n\r\n", 1)
                    header_part = parts[0]
                    body_part = parts[1]
                    
                    content_length = None
                    for line in header_part.decode('utf-8', errors='replace').split("\r\n"):
                        if line.startswith("Content-Length:"):
                            content_length = int(line.split(":", 1)[1].strip())
                            break
                            
                    if content_length is None:
                        buffer = body_part
                        continue
                        
                    if len(body_part) >= content_length:
                        json_data = body_part[:content_length]
                        buffer = body_part[content_length:]
                        try:
                            msg = json.loads(json_data.decode('utf-8', errors='replace'))
                            if "method" in msg and msg["method"] == "textDocument/publishDiagnostics":
                                params = msg.get("params", {})
                                diagnostics = params.get("diagnostics", [])
                                errors = []
                                for diag in diagnostics:
                                    start = diag.get("range", {}).get("start", {})
                                    line = start.get("line", 0) # 0-based
                                    message = diag.get("message", "")
                                    errors.append({"line": line, "message": message})
                                self.signal_emitter.diagnostics_received.emit(errors)
                        except Exception as e:
                            print("LSP JSON parse error:", e)
                    else:
                        break
            except Exception as e:
                break


def find_lsp_server(explicit=None):
    """Locate the asn1scc language server binary.

    Order: explicit path, ``ASN1SCC_LSP`` environment variable, a ``Server``
    executable next to the asn1scc compiler, then the repository's built
    server. Returns ``None`` when nothing is installed; the editor then simply
    runs without live diagnostics (local validation still reports errors).
    """
    candidates = []
    if explicit:
        candidates.append(Path(explicit))
    env = os.environ.get("ASN1SCC_LSP")
    if env:
        candidates.append(Path(env))
    compiler = os.environ.get("ASN1SCC") or shutil.which("asn1scc")
    if compiler:
        directory = Path(compiler)
        if directory.is_dir():
            candidates.append(directory / "Server")
        candidates.append(directory.parent / "Server")
    here = Path(__file__).resolve()
    for parent in here.parents:
        build = parent / "lsp" / "Server" / "Server" / "bin" / "Release" / "net10.0" / "linux-x64" / "Server"
        if build.exists():
            candidates.append(build)
            break
    for candidate in candidates:
        try:
            if candidate.is_file() and os.access(candidate, os.X_OK):
                return str(candidate)
        except OSError:
            continue
    return None


def send_lsp_message(stream, msg):
    try:
        content = json.dumps(msg).encode('utf-8')
        headers = f"Content-Length: {len(content)}\r\n\r\n".encode('utf-8')
        stream.write(headers + content)
        stream.flush()
    except Exception as e:
        print("LSP send error:", e)


class ASN1LSPClient:
    def __init__(self, server_path, current_file_path, signal_emitter, language_id="asn1"):
        self.server_path = server_path
        self.current_file_path = os.path.abspath(current_file_path)
        self.signal_emitter = signal_emitter
        self.language_id = language_id
        self.uri = Path(self.current_file_path).as_uri()
        self.process = None
        self.reader = None
        self.lsp_version = 1

    def start(self):
        try:
            self.process = subprocess.Popen(
                [self.server_path],
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL
            )
            self.reader = LSPReader(self.process.stdout, self.signal_emitter)
            self.reader.start()
            
            # Send initialize request
            init_req = {
                "jsonrpc": "2.0",
                "id": 1,
                "method": "initialize",
                "params": {
                    "processId": os.getpid(),
                    "rootUri": Path(os.path.dirname(self.current_file_path)).as_uri(),
                    "capabilities": {}
                }
            }
            send_lsp_message(self.process.stdin, init_req)
            
            # Send initialized notification
            init_notif = {
                "jsonrpc": "2.0",
                "method": "initialized",
                "params": {}
            }
            send_lsp_message(self.process.stdin, init_notif)
            
        except Exception as e:
            print("Failed to start LSP server:", e)

    def did_open(self, content):
        if not self.process:
            return
        open_notif = {
            "jsonrpc": "2.0",
            "method": "textDocument/didOpen",
            "params": {
                "textDocument": {
                    "uri": self.uri,
                    "languageId": self.language_id,
                    "version": self.lsp_version,
                    "text": content
                }
            }
        }
        send_lsp_message(self.process.stdin, open_notif)

    def did_change(self, content):
        if not self.process:
            return
        self.lsp_version += 1
        change_notif = {
            "jsonrpc": "2.0",
            "method": "textDocument/didChange",
            "params": {
                "textDocument": {
                    "uri": self.uri,
                    "version": self.lsp_version
                },
                "contentChanges": [
                    {
                        "text": content
                    }
                ]
            }
        }
        send_lsp_message(self.process.stdin, change_notif)

    def stop(self):
        if self.reader:
            self.reader.running = False
        if self.process:
            try:
                self.process.terminate()
                self.process.wait(timeout=1)
            except:
                try:
                    self.process.kill()
                except:
                    pass
            self.process = None
