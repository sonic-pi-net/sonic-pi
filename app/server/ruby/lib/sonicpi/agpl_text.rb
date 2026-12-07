#--
# This file is part of Sonic Pi: http://sonic-pi.net
# Full project source: https://github.com/sonic-pi-net/sonic-pi
# License: https://github.com/sonic-pi-net/sonic-pi/blob/main/LICENSE.md
#
# Copyright 2026 by Sam Aaron (http://sam.aaron.name).
# All rights reserved.
#
# Permission is granted for use, copying, modification, and
# distribution of modified versions of this work as long as this
# notice is included.
#++

module SonicPi
  # The AGPL's full text on the desktop Info dialog's License page (bin/qt-doc.rb). The AGPL asks that everyone given
  # the program is given the licence too: the page is compiled into the app, so every copy of the app carries it.
  # The web app and the plugin do the same in app/web/scripts/lib/agpl-text.mjs.
  module AgplText
    # The name of the section's anchor: LICENSE.md's links to COPYING become links to it. The dialog scrolls a
    # pane to a "#name" link with QTextBrowser#scrollToAnchor, which finds <a name="...">.
    ANCHOR = "agpl"

    # Returns the License page's html with COPYING's text added at the end of its body, and its links to COPYING
    # pointed there.
    def self.add(html, copying)
      linked = html.gsub('<a href="COPYING"', %Q(<a href="##{ANCHOR}"))
      text = copying.rstrip.gsub("&", "&amp;").gsub("<", "&lt;").gsub(">", "&gt;")
      section = %Q(<h2><a name="#{ANCHOR}"></a>GNU Affero General Public License</h2>\n<pre>#{text}</pre>\n)
      # the block form: the text goes in as it is, never read for \1-style references
      linked.include?("</body>") ? linked.sub(%r{</body>\s*\z}) { "#{section}</body>\n" } : linked + section
    end
  end
end
