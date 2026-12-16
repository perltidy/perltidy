# Test that a line is not broken between the parens of an empty call like
# 'DEBUG()': perl inlines a constant sub only if it finds the ')' on the
# same line as the '('.  A second run must not change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
use constant DEBUG => 0;
my $limit = DEBUG() ? 10 : 20;
print STDERR "debug\n" if DEBUG();
EOS

my @cases = (
    {
        name   => 'short lines',
        params => ['-l=10'],
        expect => <<'EOS',
use
  constant
  DEBUG =>
  0;
my $limit
  = DEBUG()
  ? 10
  : 20;
print
  STDERR
"debug\n"
  if
  DEBUG();
EOS
    },
    {
        name   => 'extrude',
        params => ['--extrude'],
        expect => <<'EOS',
use
constant
DEBUG=>
0
;
my$limit
=
DEBUG()
?
10
:
20
;
print
STDERR
"debug\n"
if
DEBUG()
;
EOS
    },
);

plan tests => 3 * @cases;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my ( $first,  $errors_1 ) = tidy( $source, @params );
    my ( $second, $errors_2 ) = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
    ok( !$errors_1 && !$errors_2, "$case->{name}: no error" );
}
