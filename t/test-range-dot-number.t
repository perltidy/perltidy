# Test that the space between a range operator and a number starting with
# a dot is kept: '1 .. .5' must not become '1 ... 5', which is a different
# range.  A second run must not change the output either.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
my @a = ( 1 .. .5 );
for my $i ( 0 .. .9e1 ) { print $i }
my @b = ( 1 .. 5 );
my @c = ( $x . .5, 1 ... .5 );
EOS

my @cases = (
    {
        name   => 'no space wanted after ..',
        params => ['-nwrs=..'],
        expect => <<'EOS',
my @a = ( 1 .. .5 );
for my $i ( 0 .. .9e1 ) { print $i }
my @b = ( 1 ..5 );
my @c = ( $x . .5, 1 ... .5 );
EOS
    },
    {
        name   => 'mangle',
        params => ['-mangle'],
        expect => <<'EOS',
my@a=(1.. .5);
for my $i(0.. .9e1){print$i}my@b=(1..5);
my@c=($x. .5,1....5);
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
