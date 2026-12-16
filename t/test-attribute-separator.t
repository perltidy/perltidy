# Test that -mangle keeps the space after an attribute with arguments when
# another attribute follows it, as in 'sub foo :Tag(x) lvalue': perl needs
# a space or a ':' between two attributes, and rejects 'Tag(x)lvalue' with
# "Invalid separator character".  A second run must not change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub f1 : Tag(x) Other { 1 }
sub f2 :Tag(x) Two(y) :Three { 2 }
my $v :Tag(a) Two = 1;
sub f3 :Tag(x)
  Other { 3 }
my @l = ( qw(a b) x 2, qw(c) );
EOS

my @cases = (
    {
        name   => 'mangle',
        params => ['-mangle'],
        expect => <<'EOS',
sub f1:Tag(x) Other{1}sub f2:Tag(x) Two(y):Three{2}my$v:Tag(a) Two=1;
sub f3:Tag(x) Other{3}my@l=(qw(a b)x 2,qw(c));
EOS
    }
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
