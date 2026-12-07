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

# Tests for SonicPi::AgplText, which qt-doc.rb uses to put the AGPL's full text (the repository's COPYING) at the end
# of the desktop Info dialog's License page.

require_relative './setup_test'
require_relative '../lib/sonicpi/agpl_text'
require_relative '../lib/sonicpi/markdown_converter'

module SonicPi
  class AgplTextTester < Minitest::Test
    COPYING = File.read(File.expand_path('../../../../COPYING', __dir__), encoding: 'utf-8')

    def unescape(s)
      s.gsub('&lt;', '<').gsub('&gt;', '>').gsub('&amp;', '&')
    end

    def test_adds_the_whole_of_copying_at_the_end_of_the_page_under_the_anchor
      page = MarkdownConverter.convert("# License\n\nSonic Pi is under the AGPL.\n")
      html = AgplText.add(page, COPYING)
      assert html.start_with?(page.sub("</body>\n", "")), "the page as it was comes first"
      at = html.index(%Q(<a name="#{AgplText::ANCHOR}"></a>))
      assert at, "the section has the anchor the dialog scrolls to"
      pre = %r{<pre>(.*)</pre>\n</body>\n\z}m.match(html[at..])
      assert pre, "the text is the last thing in the page's body, in a <pre>"
      assert_equal COPYING.rstrip, unescape(pre[1]), "every line of COPYING, unchanged once unescaped"
      assert_match(/GNU AFFERO GENERAL PUBLIC LICENSE\s+Version 3, 19 November 2007/, pre[1])
    end

    def test_escapes_the_text_so_its_addresses_show_as_text
      html = AgplText.add("<body>\n</body>\n", "see <https://www.gnu.org/licenses/> & more\n")
      assert_includes html, "<pre>see &lt;https://www.gnu.org/licenses/&gt; &amp; more</pre>"
      refute_includes html, "<https:"
    end

    def test_points_the_pages_links_to_copying_at_the_section_and_leaves_other_links_alone
      page = MarkdownConverter.convert("The full text is in [COPYING](COPYING). See [this](LICENSE.md) and [that](https://example.com/COPYING).\n")
      html = AgplText.add(page, "text\n")
      assert_includes html, %Q(<a href="##{AgplText::ANCHOR}">COPYING</a>)
      assert_includes html, '<a href="LICENSE.md">this</a>'
      assert_includes html, '<a href="https://example.com/COPYING">that</a>'
    end
  end
end
