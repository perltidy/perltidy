# Test that a key/value slice of an array like '%a[0,1]' is not broken
# between the name of the array and the '[': perl reads '%a' followed by a
# space or a newline as the hash '%a'.  The same goes for a postfix slice
# like '$r->@[0,1]' between the sigil and the '['.  A second run must not
# change the output either.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
my %h = %long_array_name[ 0, 1 ];
my @y = ( %_[0], $r->@[0], $r->%[0] );
EOS

my @cases = (
    {
        name   => 'short lines',
        params => ['-l=20'],
        expect => <<'EOS',
my %h =
  %long_array_name[
  0, 1
  ];
my @y = (
    %_[0],
    $r->@[0],
    $r->%[0]
);
EOS
    },
    {
        name   => 'extrude',
        params => ['--extrude'],
        expect => <<'EOS',
my%h
=
%long_array_name[
0
,
1
]
;
my@y
=
(
%_[
0
]
,
$r
->
@[
0
]
,
$r
->
%[
0
]
)
;
EOS
    },
);

plan tests => 2 * @cases;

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
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $source, @params );
    my $second = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
}
