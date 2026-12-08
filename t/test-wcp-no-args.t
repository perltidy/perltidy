# Test that --want-call-parens does not report calls without arguments, like
# 'shift;', 'shift || 1', 'return if $x' or '{ shift }', but still reports
# the calls with arguments which have no parens.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub f {
    my $x = shift;
    my $y = shift || 1;
    my @a = grep defined, @_;
    return unless defined $x;
    return defined ? 1 : 0 if $y;
    return if $x eq 'a';
    my $z = shift @_;
    return $x;
}
sub g { shift }
EOS

my $expect = <<'EOS';
5:defined $x: no call parens
6:return defined: no call parens
8:shift @_: no call parens
9:return $x: no call parens
EOS

plan tests => 1;

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wcp=defined shift return' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of the report
my $report = join q{},
  map { "$_\n" } grep { /^\d+:/ } split /\n/, $errorfile_string;
is( $report, $expect, '-wcp: only calls with args are reported' );
