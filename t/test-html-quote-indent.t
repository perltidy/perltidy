# Test that -html keeps the text of the code unchanged, in particular the
# leading whitespace of a line continuing a multi-line quote, which was
# printed twice.  The text of the <pre> section, without its tags and with
# the entities decoded, must be the input.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 2;

my $source = <<'EOS';
my $s = "first
    second
	tab
";
my $q = q{
    indented
};
my $re = qr/
    a+    # letters
    \d    # a digit
/x;
my @w = qw(
    alpha
    beta
);
print <<EOM;
    here-doc text
EOM
if ($s) {
    my $t = 'a
  b' . "<&>";
}
EOS

foreach my $hent ( '-hent', '-nhent' ) {
    my $html;
    my $stderr_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', '-html', '-pre', '-npod', $hent ],
        source      => \$source,
        destination => \$html,
        stderr      => \$stderr_string,
    );
    my $text = $html;
    $text =~ s{\A\s*<pre>\n}{};
    $text =~ s{</pre>\s*\z}{};
    $text =~ s/<[^>]*>//g;
    $text =~ s/&lt;/</g;
    $text =~ s/&gt;/>/g;
    $text =~ s/&quot;/"/g;
    $text =~ s/&#39;/'/g;
    $text =~ s/&amp;/&/g;
    is( $text, $source, "html text unchanged with $hent" );
}
